(* SQLite persistence for session/message/credential, mirroring
   opencode's opencode.db (packages/core/src/database/database.ts,
   session/sql.ts, credential/sql.ts, database/schema.gen.ts).

   Backend choice (see docs/SQLITE.md): the system [sqlite3] CLI as a
   long-lived child process, so no new OCaml dependency is introduced.
   The OCaml [sqlite3] bindings (5.4.2, MIT) need conf-sqlite3 build
   headers that are not present on this machine; this module keeps the
   same API shape a bindings backend would expose, so it can be swapped
   later without changing callers.

   Table shapes are the original ones: [project] (foreign-key target),
   [session_v2], [session_message], [session_part] and [credential],
   with the original column order, defaults, foreign keys and index
   names. Assistant content lives in [session_part] rows and the
   message row keeps an empty [content] envelope, as in the original
   projector with part rows enabled; [session_message.data] omits
   [id] and [type], which are columns. *)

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

(* --- SQL literal encoding -------------------------------------------------
   Every caller string reaches SQLite as CAST(x'<hex>' AS TEXT), never
   interpolated raw, so quoting/injection is impossible by construction
   and arbitrary bytes (quotes, newlines, UTF-8) round-trip. Query
   results come back hex-encoded per column for the same reason. *)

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

(* One encoded result column: 'N' for NULL, 'V' ^ hex(text) otherwise. *)
let encoded_column expr =
  "(CASE WHEN (" ^ expr ^ ") IS NULL THEN 'N' ELSE 'V' || hex(CAST((" ^ expr
  ^ ") AS TEXT)) END)"

let select_encoded columns rest =
  "SELECT "
  ^ String.concat " || '|' || " (List.map encoded_column columns)
  ^ " " ^ rest ^ ";"

let decode_row line =
  String.split_on_char '|' line
  |> List.map (fun field ->
         if field = "N" then None
         else if String.length field > 0 && field.[0] = 'V' then
           Some (hex_decode (String.sub field 1 (String.length field - 1)))
         else invalid_arg ("bad encoded field: " ^ field))

let is_encoded_row line =
  let rec fields = function
    | [] -> true
    | "N" :: rest -> fields rest
    | field :: rest ->
        String.length field > 0
        && field.[0] = 'V'
        && (let hex = String.sub field 1 (String.length field - 1) in
            String.length hex mod 2 = 0
            && String.for_all
                 (fun c ->
                   (c >= '0' && c <= '9')
                   || (c >= 'a' && c <= 'f')
                   || (c >= 'A' && c <= 'F'))
                 hex)
        && fields rest
  in
  line <> "" && fields (String.split_on_char '|' line)

(* --- child process -------------------------------------------------------- *)

type t = {
  path : string;
  sqlite3 : string;
  schema : bool;
  mutable pid : int option;
  mutable stdin_fd : Unix.file_descr option;
  mutable stdout_fd : Unix.file_descr option;
  mutable counter : int;
}

let close_fds store =
  (match store.stdin_fd with
   | Some fd -> ( try Unix.close fd with Unix.Unix_error _ -> ())
   | None -> ());
  (match store.stdout_fd with
   | Some fd -> ( try Unix.close fd with Unix.Unix_error _ -> ())
   | None -> ());
  store.stdin_fd <- None;
  store.stdout_fd <- None

let reap store =
  match store.pid with
  | None -> ()
  | Some pid ->
      store.pid <- None;
      (try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ())

let mark_dead store =
  close_fds store;
  reap store

let spawn store =
  let in_read, in_write = Unix.pipe () in
  let out_read, out_write = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
      (* Child: stdin from pipe, stdout+stderr to pipe, exec sqlite3. *)
      (try
         Unix.dup2 in_read Unix.stdin;
         Unix.dup2 out_write Unix.stdout;
         Unix.dup2 out_write Unix.stderr;
         List.iter Unix.close [ in_read; in_write; out_read; out_write ];
         Unix.execvp store.sqlite3
           [| store.sqlite3; "-batch"; "-noheader"; "-list"; "--"; store.path |]
       with _ -> ());
      Unix._exit 127
  | pid ->
      Unix.close in_read;
      Unix.close out_write;
      Unix.set_nonblock in_write;
      Unix.set_nonblock out_read;
      store.pid <- Some pid;
      store.stdin_fd <- Some in_write;
      store.stdout_fd <- Some out_read

(* Send one script and collect output lines up to a unique sentinel row.
   [.bail on] makes the CLI exit on the first SQL error; EOF before the
   sentinel is therefore the error signal, with the CLI's stderr text
   (merged into stdout) as the message. A file-backed store respawns
   lazily on the next operation; [:memory:] cannot, its data is gone. *)
let run_script store script =
  match (store.stdin_fd, store.stdout_fd) with
  | Some stdin_fd, Some stdout_fd ->
      store.counter <- store.counter + 1;
      let sentinel =
        Printf.sprintf "__lion_sqlite_done_%d__" store.counter
      in
      let payload =
        script ^ "\nSELECT " ^ encoded_column (sql_text sentinel) ^ ";\n"
      in
      let deadline = Unix.gettimeofday () +. 30. in
      let written = ref 0 in
      let pending = Buffer.create 4096 in
      let lines = ref [] in
      let chunk = Bytes.create 8192 in
      let rec pump () =
        let remaining = deadline -. Unix.gettimeofday () in
        if remaining <= 0. then begin
          (match store.pid with
           | Some pid -> ( try Unix.kill pid Sys.sigkill with _ -> ())
           | None -> ());
          mark_dead store;
          Error (Sqlite_error "sqlite3 timed out")
        end
        else
          let want_write = !written < String.length payload in
          let readable, writable, _ =
            try
              Unix.select [ stdout_fd ]
                (if want_write then [ stdin_fd ] else [])
                [] remaining
            with Unix.Unix_error (Unix.EINTR, _, _) -> ([], [], [])
          in
          (if writable <> [] then
             try
               let n =
                 Unix.write stdin_fd
                   (Bytes.unsafe_of_string payload)
                   !written
                   (String.length payload - !written)
               in
               written := !written + n
             with
             | Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
             | Unix.Unix_error _ -> written := String.length payload);
          if readable = [] then pump ()
          else
            match
              try Unix.read stdout_fd chunk 0 (Bytes.length chunk)
              with Unix.Unix_error (Unix.EAGAIN, _, _) -> -1
            with
            | -1 -> pump ()
            | 0 ->
                (* EOF: CLI exited (SQL error under .bail, or crash). *)
                let rest = Buffer.contents pending in
                if rest <> "" then lines := rest :: !lines;
                mark_dead store;
                let output =
                  List.rev !lines
                  |> List.filter (fun line -> line <> "")
                  |> String.concat "\n"
                in
                Error
                  (Sqlite_error
                     (if output = "" then "sqlite3 exited unexpectedly"
                      else output))
            | n ->
                Buffer.add_subbytes pending chunk 0 n;
                let text = Buffer.contents pending in
                let parts = String.split_on_char '\n' text in
                let complete, tail =
                  match List.rev parts with
                  | last :: rev_rest -> (List.rev rev_rest, last)
                  | [] -> ([], "")
                in
                Buffer.clear pending;
                Buffer.add_string pending tail;
                let rec scan = function
                  | [] -> pump ()
                  | line :: rest ->
                      if
                        is_encoded_row line
                        && decode_row line = [ Some sentinel ]
                      then Ok (List.rev !lines)
                      else begin
                        lines := line :: !lines;
                        scan rest
                      end
                in
                scan complete
      in
      pump ()
  | _ -> Error (Sqlite_error "sqlite3 connection is closed")

let schema_sql =
  {|
CREATE TABLE IF NOT EXISTS `project` (
  `id` text PRIMARY KEY,
  `worktree` text NOT NULL,
  `vcs` text,
  `name` text,
  `icon_url` text,
  `icon_url_override` text,
  `icon_color` text,
  `time_created` integer NOT NULL,
  `time_updated` integer NOT NULL,
  `time_initialized` integer,
  `time_active` integer DEFAULT 0 NOT NULL,
  `time_archived` integer,
  `sandboxes` text NOT NULL,
  `commands` text
);
CREATE TABLE IF NOT EXISTS `session_v2` (
  `id` text PRIMARY KEY,
  `project_id` text NOT NULL,
  `workspace_id` text,
  `parent_id` text,
  `fork_session_id` text,
  `fork_boundary` text,
  `slug` text NOT NULL,
  `directory` text NOT NULL,
  `path` text,
  `title` text,
  `version` text NOT NULL,
  `share_url` text,
  `summary_additions` integer,
  `summary_deletions` integer,
  `summary_files` integer,
  `summary_diffs` text,
  `metadata` text,
  `cost` real DEFAULT 0 NOT NULL,
  `tokens_input` integer DEFAULT 0 NOT NULL,
  `tokens_output` integer DEFAULT 0 NOT NULL,
  `tokens_reasoning` integer DEFAULT 0 NOT NULL,
  `tokens_cache_read` integer DEFAULT 0 NOT NULL,
  `tokens_cache_write` integer DEFAULT 0 NOT NULL,
  `revert` text,
  `permission` text,
  `agent` text,
  `model` text,
  `time_created` integer NOT NULL,
  `time_updated` integer NOT NULL,
  `time_busy` integer,
  `time_idle` integer,
  `time_viewed` integer,
  `idle_outcome` text,
  `time_compacting` integer,
  `time_archived` integer,
  `time_suspended` integer,
  `resume_attempts` integer DEFAULT 0 NOT NULL,
  CONSTRAINT `fk_session_v2_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
);
CREATE TABLE IF NOT EXISTS `session_message` (
  `id` text PRIMARY KEY,
  `session_id` text NOT NULL,
  `type` text NOT NULL,
  `seq` integer NOT NULL,
  `time_created` integer NOT NULL,
  `time_updated` integer NOT NULL,
  `data` text NOT NULL,
  CONSTRAINT `fk_session_message_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
);
CREATE TABLE IF NOT EXISTS `session_part` (
  `message_id` text NOT NULL,
  `session_id` text NOT NULL,
  `ordinal` integer NOT NULL,
  `type` text NOT NULL,
  `call_id` text,
  `time_created` integer NOT NULL,
  `time_updated` integer NOT NULL,
  `data` text NOT NULL,
  CONSTRAINT `session_part_pk` PRIMARY KEY(`message_id`, `ordinal`),
  CONSTRAINT `fk_session_part_message_id_session_message_id_fk` FOREIGN KEY (`message_id`) REFERENCES `session_message`(`id`) ON DELETE CASCADE,
  CONSTRAINT `fk_session_part_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
);
CREATE TABLE IF NOT EXISTS `credential` (
  `id` text PRIMARY KEY,
  `integration_id` text,
  `label` text NOT NULL,
  `value` text NOT NULL,
  `connector_id` text,
  `method_id` text,
  `active` integer,
  `time_created` integer NOT NULL,
  `time_updated` integer NOT NULL
);
CREATE INDEX IF NOT EXISTS `session_v2_project_idx` ON `session_v2` (`project_id`);
CREATE INDEX IF NOT EXISTS `session_v2_workspace_idx` ON `session_v2` (`workspace_id`);
CREATE INDEX IF NOT EXISTS `session_v2_parent_time_updated_idx` ON `session_v2` (`parent_id`,`time_updated`);
CREATE INDEX IF NOT EXISTS `session_v2_time_suspended_idx` ON `session_v2` (`time_suspended`) WHERE "session_v2"."time_suspended" is not null;
CREATE UNIQUE INDEX IF NOT EXISTS `session_message_session_seq_idx` ON `session_message` (`session_id`,`seq`);
CREATE INDEX IF NOT EXISTS `session_message_session_type_seq_idx` ON `session_message` (`session_id`,`type`,`seq`);
CREATE INDEX IF NOT EXISTS `session_message_session_time_created_id_idx` ON `session_message` (`session_id`,`time_created`,`id`);
CREATE INDEX IF NOT EXISTS `session_message_time_created_idx` ON `session_message` (`time_created`);
CREATE INDEX IF NOT EXISTS `session_part_session_message_idx` ON `session_part` (`session_id`,`message_id`,`ordinal`);
|}

(* database.ts pragmas, in the original order. *)
let bootstrap_sql =
  ".bail on\n.mode list\n.headers off\n"
  ^ "PRAGMA journal_mode = WAL;\n"
  ^ "PRAGMA synchronous = NORMAL;\n"
  ^ "PRAGMA busy_timeout = 5000;\n"
  ^ "PRAGMA cache_size = -64000;\n"
  ^ "PRAGMA foreign_keys = ON;\n" ^ schema_sql

let mkdir_p dir =
  let rec go path =
    if path = "" || path = "." || Sys.file_exists path then ()
    else begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go dir

(* database.ts restrictToOwner: create missing file 0600, chmod the
   database and any existing -wal/-shm sidecars to 0600 (non-Windows). *)
let restrict_to_owner path =
  if path <> ":memory:" then begin
    mkdir_p (Filename.dirname path);
    if not (Sys.file_exists path) then begin
      let fd = Unix.openfile path [ Unix.O_CREAT; Unix.O_WRONLY ] 0o600 in
      Unix.close fd
    end;
    List.iter
      (fun file ->
        try Unix.chmod file 0o600 with Unix.Unix_error _ -> ())
      [ path; path ^ "-wal"; path ^ "-shm" ]
  end

let connect store =
  spawn store;
  let script =
    if store.schema then bootstrap_sql
    else
      (* Pragmas only: migrations own the schema on an existing
         database, and pre-creating subset tables would collide
         with their CREATE TABLE statements. *)
      ".bail on\n.mode list\n.headers off\n"
      ^ "PRAGMA journal_mode = WAL;\n"
      ^ "PRAGMA synchronous = NORMAL;\n"
      ^ "PRAGMA busy_timeout = 5000;\n"
      ^ "PRAGMA cache_size = -64000;\n"
      ^ "PRAGMA foreign_keys = ON;\n"
  in
  match run_script store script with
  | Ok _ ->
      restrict_to_owner store.path;
      Ok ()
  | Error error ->
      mark_dead store;
      Error error

let open_store ?(sqlite3 = "sqlite3") ?(schema = true) path =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  restrict_to_owner path;
  let store =
    {
      path;
      sqlite3;
      schema;
      pid = None;
      stdin_fd = None;
      stdout_fd = None;
      counter = 0;
    }
  in
  match connect store with Ok () -> Ok store | Error e -> Error e

(* Global_paths.db already applies OPENCODE_DB / XDG rules. *)
let open_default ?sqlite3 () =
  open_store ?sqlite3 (Global_paths.current ()).Global_paths.db

let close store =
  (match store.stdin_fd with
   | Some _ -> ignore (run_script store ".quit")
   | None -> ());
  mark_dead store

let ensure_open store =
  match store.pid with
  | Some _ -> Ok ()
  | None ->
      if store.path = ":memory:" then
        Error
          (Sqlite_error
             "sqlite3 connection is closed and :memory: cannot be reopened")
      else connect store

(* Low-level escape hatch: run caller-built SQL, return raw output
   lines. Callers must not interpolate untrusted input; the typed CRUD
   below never does. *)
let exec store script =
  let* () = ensure_open store in
  run_script store script

let query store columns rest =
  let* lines = exec store (select_encoded columns rest) in
  try
    Ok
      (List.filter_map
         (fun line ->
           if is_encoded_row line then Some (decode_row line) else None)
         lines)
  with Invalid_argument message -> Error (Decode_error message)

let query_one store columns rest =
  let* rows = query store columns rest in
  Ok (match rows with row :: _ -> Some row | [] -> None)

let exists store table id =
  let* row =
    query_one store [ "1" ]
      ("FROM " ^ table ^ " WHERE id = " ^ sql_text id ^ " LIMIT 1")
  in
  Ok (Option.is_some row)

let now_ms () = Message.now_ms ()

let int64_of_text = function
  | Some text -> (
      try Ok (Int64.of_string text)
      with Failure _ -> Error (Decode_error ("bad integer: " ^ text)))
  | None -> Error (Decode_error "missing integer")

let int_of_text value =
  let* v = int64_of_text value in
  Ok (Int64.to_int v)

(* --- project -------------------------------------------------------------- *)

type project = {
  project_id : string;
  worktree : string;
  vcs : string option;
  name : string option;
}

(* project/sql.ts upsertProject: insert with sandboxes [], on conflict
   update vcs only. *)
let upsert_project store ~id ~worktree ?vcs ?name () =
  let now = now_ms () in
  let script =
    "INSERT INTO project (id, worktree, vcs, name, time_created, \
     time_updated, time_active, sandboxes) VALUES ("
    ^ String.concat ", "
        [
          sql_text id;
          sql_text worktree;
          sql_text_opt vcs;
          sql_text_opt name;
          sql_int64 now;
          sql_int64 now;
          sql_int64 now;
          sql_text "[]";
        ]
    ^ ") ON CONFLICT(id) DO UPDATE SET vcs = excluded.vcs, \
       time_updated = excluded.time_updated;"
  in
  let* _ = exec store script in
  Ok ()

let get_project store id =
  let* row =
    query_one store [ "id"; "worktree"; "vcs"; "name" ]
      ("FROM project WHERE id = " ^ sql_text id)
  in
  match row with
  | None -> Ok None
  | Some [ Some project_id; Some worktree; vcs; name ] ->
      Ok (Some { project_id; worktree; vcs; name })
  | Some _ -> Error (Decode_error "bad project row")

(* --- session -------------------------------------------------------------- *)

(* Columns Session.t does not carry yet; required when a row is first
   inserted because project_id/slug/directory/version are NOT NULL in
   the original schema. *)
type session_location = {
  project_id : string;
  directory : string;
  slug : string;
  version : string;
  workspace_id : string option;
  path : string option;
}

let model_to_sql = function
  | None -> "NULL"
  | Some model ->
      sql_text
        (Message_json.json_to_string (Message_json.model_ref_to_json model))

let model_of_sql = function
  | None -> Ok None
  | Some text -> (
      match Message_json.json_of_string text with
      | Error message -> Error (Decode_error message)
      | Ok json -> (
          match Message_json.model_ref_of_json json with
          | Error message -> Error (Decode_error message)
          | Ok model ->
              (* session/info.ts fromRow: variant defaults to "default". *)
              let variant =
                match model.Message.variant with
                | Some _ -> model.Message.variant
                | None -> Some "default"
              in
              Ok (Some { model with Message.variant })))

let session_of_row = function
  | [ Some id; parentID; title; agent; model; time_created; time_updated ] ->
      let* model = model_of_sql model in
      let* time_created = int64_of_text time_created in
      let* time_updated = int64_of_text time_updated in
      Ok
        {
          Session.id;
          parentID;
          agent;
          model;
          title;
          time_created;
          time_updated;
          messages_rev = [];
        }
  | _ -> Error (Decode_error "bad session row")

let session_columns =
  [ "id"; "parent_id"; "title"; "agent"; "model"; "time_created"; "time_updated" ]

let put_session store ?location (session : Session.t) =
  let* present = exists store "session_v2" session.Session.id in
  if present then
    let location_sets =
      match location with
      | None -> []
      | Some loc ->
          [
            "project_id = " ^ sql_text loc.project_id;
            "workspace_id = " ^ sql_text_opt loc.workspace_id;
            "slug = " ^ sql_text loc.slug;
            "directory = " ^ sql_text loc.directory;
            "path = " ^ sql_text_opt loc.path;
            "version = " ^ sql_text loc.version;
          ]
    in
    let script =
      "UPDATE session_v2 SET "
      ^ String.concat ", "
          ([
             "parent_id = " ^ sql_text_opt session.Session.parentID;
             "title = " ^ sql_text_opt session.Session.title;
             "agent = " ^ sql_text_opt session.Session.agent;
             "model = " ^ model_to_sql session.Session.model;
             "time_updated = " ^ sql_int64 session.Session.time_updated;
           ]
          @ location_sets)
      ^ " WHERE id = " ^ sql_text session.Session.id ^ ";"
    in
    let* _ = exec store script in
    Ok session
  else
    match location with
    | None ->
        Error
          (Invalid
             "session_location is required to insert a new session row \
              (project_id, directory, slug, version are NOT NULL)")
    | Some loc ->
        let script =
          "INSERT INTO session_v2 (id, project_id, workspace_id, \
           parent_id, slug, directory, path, title, version, agent, \
           model, time_created, time_updated) VALUES ("
          ^ String.concat ", "
              [
                sql_text session.Session.id;
                sql_text loc.project_id;
                sql_text_opt loc.workspace_id;
                sql_text_opt session.Session.parentID;
                sql_text loc.slug;
                sql_text loc.directory;
                sql_text_opt loc.path;
                sql_text_opt session.Session.title;
                sql_text loc.version;
                sql_text_opt session.Session.agent;
                model_to_sql session.Session.model;
                sql_int64 session.Session.time_created;
                sql_int64 session.Session.time_updated;
              ]
          ^ ");"
        in
        let* _ = exec store script in
        Ok session

(* --- message -------------------------------------------------------------- *)

(* Stored data: encoded message without id/type (columns carry them);
   assistant content moves to session_part rows, envelope keeps
   content: [] exactly like the original projector. *)
let message_data_sql message =
  match Message_json.to_json message with
  | Message.Object fields ->
      let fields =
        List.filter (fun (name, _) -> name <> "id" && name <> "type") fields
      in
      let fields, parts =
        match message with
        | Message.Assistant m when m.content <> [] ->
            ( List.map
                (fun (name, value) ->
                  if name = "content" then (name, Message.Array [])
                  else (name, value))
                fields,
              m.content )
        | _ -> (fields, [])
      in
      (Message_json.json_to_string (Message.Object fields), parts)
  | _ -> assert false

let part_insert_sql session_id message_id ordinal part time_created time_updated
    =
  let call_id =
    match part with Message.Tool t -> Some t.id | _ -> None
  in
  "INSERT INTO session_part (message_id, session_id, ordinal, type, \
   call_id, time_created, time_updated, data) VALUES ("
  ^ String.concat ", "
      [
        sql_text message_id;
        sql_text session_id;
        sql_int ordinal;
        sql_text (Message.assistant_content_type part);
        sql_text_opt call_id;
        sql_int64 time_created;
        sql_int64 time_updated;
        sql_text
          (Message_json.json_to_string
             (Message_json.assistant_content_to_json part));
      ]
  ^ ");"

let message_insert_sql session_id seq message =
  let data, parts = message_data_sql message in
  let time_created = Message.time_created message in
  "INSERT INTO session_message (id, session_id, type, seq, \
   time_created, time_updated, data) VALUES ("
  ^ String.concat ", "
      [
        sql_text (Message.id message);
        sql_text session_id;
        sql_text (Message.type_name message);
        sql_int seq;
        sql_int64 time_created;
        sql_int64 time_created;
        sql_text data;
      ]
  ^ ");\n"
  ^ String.concat "\n"
      (List.mapi
         (fun ordinal part ->
           part_insert_sql session_id (Message.id message) ordinal part
             time_created time_created)
         parts)

let append_message store session_id message =
  let* present = exists store "session_v2" session_id in
  if not present then Error (Not_found session_id)
  else
    let* row =
      query_one store [ "COALESCE(MAX(seq), -1) + 1" ]
        ("FROM session_message WHERE session_id = " ^ sql_text session_id)
    in
    let* seq =
      match row with
      | Some [ value ] -> int_of_text value
      | _ -> Error (Decode_error "bad seq row")
    in
    let script =
      "BEGIN IMMEDIATE;\n"
      ^ message_insert_sql session_id seq message
      ^ "\nUPDATE session_v2 SET time_updated = "
      ^ sql_int64 (now_ms ())
      ^ " WHERE id = " ^ sql_text session_id ^ ";\nCOMMIT;"
    in
    let* _ = exec store script in
    Ok seq

let decode_message_row store = function
  | [ Some id; Some _session_id; Some type_; _seq; Some data ] ->
      let* parts_rows =
        query store [ "data" ]
          ("FROM session_part WHERE message_id = " ^ sql_text id
         ^ " ORDER BY ordinal ASC")
      in
      let* parts =
        List.fold_right
          (fun row acc ->
            let* rest = acc in
            match row with
            | [ Some part_data ] -> (
                match Message_json.json_of_string part_data with
                | Error message -> Error (Decode_error message)
                | Ok json -> (
                    match Message_json.assistant_content_of_json json with
                    | Ok part -> Ok (part :: rest)
                    | Error message -> Error (Decode_error message)))
            | _ -> Error (Decode_error "bad session_part row"))
          parts_rows (Ok [])
      in
      (match Message_json.json_of_string data with
       | Error message -> Error (Decode_error message)
       | Ok (Message.Object fields) ->
           (* history.ts rowInput: {...data, id, type}; parts merge
              ahead of any inline content. *)
           let fields =
             if parts = [] then fields
             else
               let inline =
                 match List.assoc_opt "content" fields with
                 | Some (Message.Array items) -> items
                 | _ -> []
               in
               let content =
                 Message.Array
                   (List.map Message_json.assistant_content_to_json parts
                   @ inline)
               in
               ("content", content)
               :: List.filter (fun (name, _) -> name <> "content") fields
           in
           let json =
             Message.Object
               (fields
               @ [ ("id", Message.String id); ("type", Message.String type_) ])
           in
           (match Message_json.of_json json with
            | Ok message -> Ok message
            | Error message -> Error (Decode_error message))
       | Ok _ -> Error (Decode_error "session_message.data is not an object"))
  | _ -> Error (Decode_error "bad session_message row")

let messages store session_id ?(order = Session_store.Desc) ?limit ?type_ () =
  let* present = exists store "session_v2" session_id in
  if not present then Error (Not_found session_id)
  else
    let direction = match order with Session_store.Asc -> "ASC" | Desc -> "DESC" in
    let type_filter =
      match type_ with
      | None -> ""
      | Some wanted -> " AND type = " ^ sql_text wanted
    in
    let limit_sql =
      match limit with None -> "" | Some n -> " LIMIT " ^ sql_int n
    in
    let* rows =
      query store [ "id"; "session_id"; "type"; "seq"; "data" ]
        ("FROM session_message WHERE session_id = " ^ sql_text session_id
        ^ type_filter ^ " ORDER BY seq " ^ direction ^ limit_sql)
    in
    List.fold_right
      (fun row acc ->
        let* rest = acc in
        let* message = decode_message_row store row in
        Ok (message :: rest))
      rows (Ok [])

let get_message store message_id =
  let* row =
    query_one store [ "id"; "session_id"; "type"; "seq"; "data" ]
      ("FROM session_message WHERE id = " ^ sql_text message_id)
  in
  match row with
  | None -> Ok None
  | Some ([ _; Some session_id; _; _; _ ] as row) ->
      let* message = decode_message_row store row in
      Ok (Some (session_id, message))
  | Some _ -> Error (Decode_error "bad session_message row")

let update_message store session_id message =
  let* present = exists store "session_message" (Message.id message) in
  if not present then Ok false
  else
    let data, parts = message_data_sql message in
    let now = now_ms () in
    let script =
      "BEGIN IMMEDIATE;\nUPDATE session_message SET type = "
      ^ sql_text (Message.type_name message)
      ^ ", time_updated = " ^ sql_int64 now ^ ", data = " ^ sql_text data
      ^ " WHERE id = " ^ sql_text (Message.id message)
      ^ " AND session_id = " ^ sql_text session_id
      ^ ";\nDELETE FROM session_part WHERE message_id = "
      ^ sql_text (Message.id message) ^ ";\n"
      ^ String.concat "\n"
          (List.mapi
             (fun ordinal part ->
               part_insert_sql session_id (Message.id message) ordinal part
                 (Message.time_created message) now)
             parts)
      ^ "\nCOMMIT;"
    in
    let* _ = exec store script in
    Ok true

let delete_message store message_id =
  let* present = exists store "session_message" message_id in
  if not present then Ok false
  else
    (* session_part rows cascade via foreign key. *)
    let* _ =
      exec store
        ("DELETE FROM session_message WHERE id = " ^ sql_text message_id ^ ";")
    in
    Ok true

(* Row plus full history replacement, in one transaction. *)
let save_session store ?location (session : Session.t) =
  let* _ = put_session store ?location session in
  let history = Session.history session in
  let script =
    "BEGIN IMMEDIATE;\nDELETE FROM session_message WHERE session_id = "
    ^ sql_text session.Session.id ^ ";\n"
    ^ String.concat "\n"
        (List.mapi
           (fun seq message -> message_insert_sql session.Session.id seq message)
           history)
    ^ "\nCOMMIT;"
  in
  let* _ = exec store script in
  Ok session

let get_session store session_id =
  let* row =
    query_one store session_columns
      ("FROM session_v2 WHERE id = " ^ sql_text session_id)
  in
  match row with
  | None -> Ok None
  | Some row ->
      let* session = session_of_row row in
      let* history =
        messages store session_id ~order:Session_store.Asc ()
      in
      session.Session.messages_rev <- List.rev history;
      Ok (Some session)

(* store.ts titlePattern: % -> *, _ -> ?, cased letters become a
   case class, GLOB metacharacters stay literal. ASCII case folding
   here; the original also folds single-char Unicode case forms. *)
let title_pattern search =
  let buf = Buffer.create (String.length search + 2) in
  Buffer.add_char buf '*';
  String.iter
    (fun c ->
      match c with
      | '%' -> Buffer.add_char buf '*'
      | '_' -> Buffer.add_char buf '?'
      | ('a' .. 'z' | 'A' .. 'Z') as c ->
          Buffer.add_char buf '[';
          Buffer.add_char buf (Char.lowercase_ascii c);
          Buffer.add_char buf (Char.uppercase_ascii c);
          Buffer.add_char buf ']'
      | ('*' | '?' | '[') as c ->
          Buffer.add_char buf '[';
          Buffer.add_char buf c;
          Buffer.add_char buf ']'
      | c -> Buffer.add_char buf c)
    search;
  Buffer.add_char buf '*';
  Buffer.contents buf

(* Listed sessions carry no loaded history, like the original Info. *)
let list_sessions store ?(order = Session_store.Desc)
    ?(parent = Session_store.All) ?search ?directory ?project_id ?archived
    ?(limit = 50) () =
  let conditions = ref [] in
  let add condition = conditions := condition :: !conditions in
  (match parent with
   | Session_store.All -> ()
   | Session_store.Root -> add "parent_id IS NULL"
   | Session_store.Parent parent_id ->
       add ("parent_id = " ^ sql_text parent_id));
  (match search with
   | Some pattern when pattern <> "" ->
       add ("title GLOB " ^ sql_text (title_pattern pattern))
   | _ -> ());
  (match directory with
   | Some directory -> add ("directory = " ^ sql_text directory)
   | None -> ());
  (match project_id with
   | Some project_id -> add ("project_id = " ^ sql_text project_id)
   | None -> ());
  (match archived with
   | Some true -> add "time_archived IS NOT NULL"
   | Some false -> add "time_archived IS NULL"
   | None -> ());
  let where =
    match !conditions with
    | [] -> ""
    | conditions -> " WHERE " ^ String.concat " AND " (List.rev conditions)
  in
  let direction = match order with Session_store.Asc -> "ASC" | Desc -> "DESC" in
  let* rows =
    query store session_columns
      ("FROM session_v2" ^ where ^ " ORDER BY time_updated " ^ direction
     ^ ", id " ^ direction ^ " LIMIT " ^ sql_int limit)
  in
  List.fold_right
    (fun row acc ->
      let* rest = acc in
      let* session = session_of_row row in
      Ok (session :: rest))
    rows (Ok [])

let children store session_id =
  list_sessions store ~parent:(Session_store.Parent session_id)
    ~limit:max_int ()

(* Session_store.create semantics over SQLite. *)
let create_session store ?id ?parentID ?agent ?model ?title ~location () =
  let session_id =
    match id with Some id -> id | None -> Message.create_session_id ()
  in
  let* existing = get_session store session_id in
  match existing with
  | Some recorded -> Ok recorded
  | None -> (
      let* parent_ok =
        match parentID with
        | None -> Ok true
        | Some parent_id -> exists store "session_v2" parent_id
      in
      if not parent_ok then
        Error (Not_found (Option.value parentID ~default:""))
      else
        let session =
          Session.create ?parentID ?agent ?model ?title session_id
        in
        put_session store ~location session)

(* Recursive delete like Session_store.remove: parent row first, then
   descendants; message/part rows cascade by foreign key. *)
let remove_session store session_id =
  let* present = exists store "session_v2" session_id in
  if not present then Error (Not_found session_id)
  else
    let* rows =
      query store [ "id" ]
        ("FROM (WITH RECURSIVE descendants(id) AS (SELECT id FROM \
          session_v2 WHERE parent_id = "
        ^ sql_text session_id
        ^ " UNION ALL SELECT s.id FROM session_v2 s JOIN descendants d \
           ON s.parent_id = d.id) SELECT id FROM descendants)")
    in
    let descendant_ids =
      List.filter_map (function [ Some id ] -> Some id | _ -> None) rows
    in
    let script =
      "BEGIN IMMEDIATE;\n"
      ^ String.concat "\n"
          (List.map
             (fun id ->
               "DELETE FROM session_v2 WHERE id = " ^ sql_text id ^ ";")
             (session_id :: descendant_ids))
      ^ "\nCOMMIT;"
    in
    let* _ = exec store script in
    Ok ()

let delete_session = remove_session

(* --- credential ----------------------------------------------------------- *)
(* credential.ts service semantics over the credential table. Rows with
   a NULL integration_id are legacy rows the original skips on read. *)

let credential_columns =
  [ "id"; "integration_id"; "label"; "value"; "active"; "time_created" ]

let credential_of_row = function
  | [ Some id; Some integration_id; Some label; Some value; active; _ ] -> (
      match Credential.value_of_string value with
      | Ok value ->
          Ok
            (Some
               {
                 Credential.id;
                 integration_id;
                 label;
                 active = (active = Some "1");
                 value;
               })
      | Error message -> Error (Decode_error message))
  | [ _; None; _; _; _; _ ] -> Ok None
  | _ -> Error (Decode_error "bad credential row")

let credential_rows store where =
  let* rows =
    query store credential_columns
      ("FROM credential" ^ where
     ^ " ORDER BY active ASC, time_created ASC, id ASC")
  in
  List.fold_right
    (fun row acc ->
      let* rest = acc in
      let* entry = credential_of_row row in
      Ok (match entry with Some entry -> entry :: rest | None -> rest))
    rows (Ok [])

let credential_all store = credential_rows store ""

let credential_list store integration_id =
  credential_rows store (" WHERE integration_id = " ^ sql_text integration_id)

let credential_get store id =
  let* row =
    query_one store credential_columns
      ("FROM credential WHERE id = " ^ sql_text id)
  in
  match row with None -> Ok None | Some row -> credential_of_row row

(* currentActive: active desc, time_created desc, id desc. A legacy
   row with NULL active can still be the selection. *)
let credential_active store integration_id =
  let* row =
    query_one store credential_columns
      ("FROM credential WHERE integration_id = " ^ sql_text integration_id
     ^ " ORDER BY active DESC, time_created DESC, id DESC LIMIT 1")
  in
  match row with None -> Ok None | Some row -> credential_of_row row

let credential_create store ?id ?label ?activate ~integration_id value =
  let id = Option.value id ~default:(Credential.create_id ()) in
  let* present = exists store "credential" id in
  if present then Error (Invalid ("credential already exists: " ^ id))
  else
    let* current = credential_active store integration_id in
    let activate =
      match activate with
      | Some false -> Option.is_none current
      | _ -> true
    in
    let now = now_ms () in
    let entry =
      {
        Credential.id;
        integration_id;
        label = Option.value label ~default:"default";
        active = activate;
        value;
      }
    in
    let deactivate =
      if activate then
        "UPDATE credential SET active = 0 WHERE integration_id = "
        ^ sql_text integration_id ^ ";\n"
      else
        match current with
        | Some current when not current.Credential.active ->
            (* Pin the legacy selection before inserting a newer row. *)
            "UPDATE credential SET active = 1 WHERE id = "
            ^ sql_text current.Credential.id ^ ";\n"
        | _ -> ""
    in
    let script =
      "BEGIN IMMEDIATE;\n" ^ deactivate
      ^ "INSERT INTO credential (id, integration_id, label, value, \
         active, time_created, time_updated) VALUES ("
      ^ String.concat ", "
          [
            sql_text id;
            sql_text integration_id;
            sql_text entry.Credential.label;
            sql_text (Credential.value_to_string value);
            sql_bool activate;
            sql_int64 now;
            sql_int64 now;
          ]
      ^ ");\nCOMMIT;"
    in
    let* _ = exec store script in
    Ok entry

let credential_activate store id =
  let* entry = credential_get store id in
  match entry with
  | None -> Ok false
  | Some entry ->
      let* current = credential_active store entry.Credential.integration_id in
      (match current with
       | Some current when current.Credential.id = id -> Ok true
       | _ ->
           let script =
             "BEGIN IMMEDIATE;\nUPDATE credential SET active = 0 WHERE \
              integration_id = "
             ^ sql_text entry.Credential.integration_id
             ^ ";\nUPDATE credential SET active = 1 WHERE id = "
             ^ sql_text id ^ ";\nCOMMIT;"
           in
           let* _ = exec store script in
           Ok true)

let credential_update store id ?label ?value () =
  let* entry = credential_get store id in
  match entry with
  | None -> Ok false
  | Some entry ->
      if label = None && value = None then Ok true
      else if label = Some entry.Credential.label && value = None then
        Ok true
      else
        let sets =
          (match label with
           | Some label -> [ "label = " ^ sql_text label ]
           | None -> [])
          @ (match value with
             | Some value ->
                 [ "value = " ^ sql_text (Credential.value_to_string value) ]
             | None -> [])
          @ [ "time_updated = " ^ sql_int64 (now_ms ()) ]
        in
        let* _ =
          exec store
            ("UPDATE credential SET " ^ String.concat ", " sets
           ^ " WHERE id = " ^ sql_text id ^ ";")
        in
        Ok true

let credential_remove store id =
  let* entry = credential_get store id in
  match entry with
  | None ->
      (* Original remove still deletes a legacy NULL-integration row. *)
      let* present = exists store "credential" id in
      if not present then Ok false
      else
        let* _ =
          exec store
            ("DELETE FROM credential WHERE id = " ^ sql_text id ^ ";")
        in
        Ok true
  | Some entry ->
      let* current = credential_active store entry.Credential.integration_id in
      let was_active =
        match current with
        | Some current -> current.Credential.id = id
        | None -> false
      in
      let* _ =
        exec store
          ("DELETE FROM credential WHERE id = " ^ sql_text id ^ ";")
      in
      if not was_active then Ok true
      else
        let* replacement =
          query_one store [ "id" ]
            ("FROM credential WHERE integration_id = "
            ^ sql_text entry.Credential.integration_id
            ^ " ORDER BY time_created DESC, id DESC LIMIT 1")
        in
        (match replacement with
         | Some [ Some replacement_id ] ->
             let script =
               "BEGIN IMMEDIATE;\nUPDATE credential SET active = 0 \
                WHERE integration_id = "
               ^ sql_text entry.Credential.integration_id
               ^ ";\nUPDATE credential SET active = 1 WHERE id = "
               ^ sql_text replacement_id ^ ";\nCOMMIT;"
             in
             let* _ = exec store script in
             Ok true
         | _ -> Ok true)
