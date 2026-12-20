(* Session full-text search, mirroring opencode's
   packages/core/src/session/{search,search-index,search-build}.ts:
   a SQLite-maintained FTS5 index (porter unicode61 remove_diacritics
   2) over session titles and user/assistant/compaction text, kept
   current by triggers on session_v2/session_message/session_part,
   built in chunks with the cursor in kv key [session.search], and
   queried with bm25(session_search, 3.0, 2.0, 1.5, 1.0).

   Layouts: [compact] is a contentless FTS5 table
   (contentless_delete, SQLite 3.43+); [text] keeps the indexed text
   in session_search_document for older SQLite, at about three times
   the size. [ensure] probes which layout this SQLite can create. *)

let version = 1
let max_text = 64 * 1024
let max_chunk_bytes = 1024 * 1024
let chunk_limit = 50
let snippet_context = 120
let max_matches_per_session = 3
let state_key = "session.search"
let index_unavailable = "Session search index is unavailable."

type layout = Compact | Text

let layout_name = function Compact -> "compact" | Text -> "text"

let layout_of_name = function
  | "compact" -> Some Compact
  | "text" -> Some Text
  | _ -> None

type state = {
  version : int;
  layout : layout;
  status : [ `Building | `Done | `Failed ];
  phase : [ `Titles | `Messages ];
  after : string option;
  processed : int;
  total : int;
  skipped : int;
  error : string option;
}

type ensured =
  | Newer
  | Unsupported of string
  | Ready of state

(* Letters the tokenizer's remove_diacritics leaves alone because they
   aren't a base letter plus a mark, as in Lucene's ASCII folding. *)
let folds =
  [
    ("đ", "d"); ("Đ", "D"); ("ð", "d"); ("Ð", "D"); ("ł", "l");
    ("Ł", "L"); ("ø", "o"); ("Ø", "O"); ("ħ", "h"); ("Ħ", "H");
    ("ı", "i"); ("ŋ", "n"); ("Ŋ", "N"); ("ß", "ss"); ("æ", "ae");
    ("Æ", "AE"); ("œ", "oe"); ("Œ", "OE"); ("þ", "th"); ("Þ", "TH");
  ]

let replace_all text from into =
  let rec go acc start =
    let rec find i =
      if i + String.length from > String.length text then None
      else if String.sub text i (String.length from) = from then Some i
      else find (i + 1)
    in
    match find start with
    | None -> acc ^ String.sub text start (String.length text - start)
    | Some i ->
        go
          (acc ^ String.sub text start (i - start) ^ into)
          (i + String.length from)
  in
  if from = "" then text else go "" 0

(* Applies the same extra-letter ASCII folds the source view indexes. *)
let fold_text value =
  List.fold_left (fun text (from, into) -> replace_all text from into) value folds

let columns = "title, summary, user_text, assistant_text"
let tokenizer = "tokenize='porter unicode61 remove_diacritics 2'"
let indexed_types = "'user', 'assistant', 'compaction'"

let fold_column column =
  List.fold_left
    (fun text (from, into) ->
      Printf.sprintf "replace(%s, '%s', '%s')" text from into)
    column folds
  ^ " AS " ^ column

(* One row per title or message with text to index: user text, a
   finished assistant's text (part rows, then inline content), a
   completed compaction's summary. Rows that are not JSON objects are
   passed rather than failing the write that queued them; each column
   keeps its first [max_text] characters. *)
let source_view =
  Printf.sprintf
    "CREATE VIEW session_search_source AS\n\
     SELECT source_id, session_id, %s, %s, %s, %s FROM (\n\
    \  SELECT id AS source_id, id AS session_id, substr(title, 1, %d) AS title, NULL AS summary, NULL AS user_text, NULL AS assistant_text\n\
    \  FROM session_v2 WHERE trim(coalesce(title, '')) <> ''\n\
    \  UNION ALL\n\
    \  SELECT m.id, m.session_id, NULL,\n\
    \    CASE WHEN m.type = 'compaction' AND json_extract(m.data, '$.status') = 'completed'\n\
    \      THEN nullif(substr(json_extract(m.data, '$.summary'), 1, %d), '') END,\n\
    \    CASE WHEN m.type = 'user' THEN nullif(substr(json_extract(m.data, '$.text'), 1, %d), '') END,\n\
    \    CASE WHEN m.type = 'assistant' AND json_extract(m.data, '$.time.completed') IS NOT NULL THEN substr((\n\
    \      SELECT group_concat(t, char(10) || char(10)) FROM (\n\
    \        SELECT 0 AS o, p.ordinal AS k, substr(json_extract(p.data, '$.text'), 1, %d) AS t\n\
    \        FROM session_part AS p WHERE p.message_id = m.id AND p.type = 'text' AND json_valid(p.data)\n\
    \        UNION ALL\n\
    \        SELECT 1, c.key, substr(json_extract(m.data, c.fullkey || '.text'), 1, %d)\n\
    \        FROM json_each(m.data, '$.content') AS c WHERE json_extract(m.data, c.fullkey || '.type') = 'text'\n\
    \        ORDER BY 1, 2\n\
    \      ) WHERE trim(t) <> ''\n\
    \    ), 1, %d) END\n\
    \  FROM session_message AS m\n\
    \  WHERE m.type IN (%s) AND json_valid(m.data) AND json_type(m.data) = 'object'\n\
     ) WHERE coalesce(title, summary, user_text, assistant_text) IS NOT NULL"
    (fold_column "title") (fold_column "summary") (fold_column "user_text")
    (fold_column "assistant_text") max_text max_text max_text max_text max_text
    max_text indexed_types

(* OR and CASE short-circuit, so json_extract never sees invalid JSON. *)
let finished row =
  Printf.sprintf
    "(%s.type <> 'assistant' OR NOT json_valid(%s.data) OR json_extract(%s.data, '$.time.completed') IS NOT NULL)"
    row row row

let parent_finished row =
  Printf.sprintf
    "EXISTS (SELECT 1 FROM session_message AS m WHERE m.id = %s.message_id AND m.type = 'assistant' AND json_valid(m.data) AND json_extract(m.data, '$.time.completed') IS NOT NULL)"
    row

let remove_sql layout id =
  match layout with
  | Compact ->
      Printf.sprintf
        "DELETE FROM session_search WHERE rowid = (SELECT id FROM session_search_document WHERE source_id = %s); DELETE FROM session_search_document WHERE source_id = %s;"
        id id
  | Text ->
      Printf.sprintf "DELETE FROM session_search_document WHERE source_id = %s;" id

(* Compact inserts a document row per existing source, even one
   without text, so the index row can be written from one view read. *)
let reindex_sql layout id session =
  match layout with
  | Compact ->
      Printf.sprintf
        "%s INSERT INTO session_search_document (source_id, session_id) VALUES (%s, %s); INSERT INTO session_search (rowid, %s) SELECT document.id, source.title, source.summary, source.user_text, source.assistant_text FROM session_search_source AS source, session_search_document AS document WHERE source.source_id = %s AND document.source_id = %s;"
        (remove_sql layout id) id session columns id id
  | Text ->
      Printf.sprintf
        "DELETE FROM session_search_document WHERE source_id = %s; INSERT INTO session_search_document (source_id, session_id, %s) SELECT source_id, session_id, %s FROM session_search_source WHERE source_id = %s;"
        id columns columns id

(* A streaming assistant is not indexed until it finishes, so it
   keeps its last finished text meanwhile. *)
let source_triggers layout =
  [
    ( "session_search_message_insert",
      Printf.sprintf
        "AFTER INSERT ON session_message WHEN NEW.type IN (%s) AND %s BEGIN %s END"
        indexed_types (finished "NEW")
        (reindex_sql layout "NEW.id" "NEW.session_id") );
    ( "session_search_message_update",
      Printf.sprintf
        "AFTER UPDATE OF type, data ON session_message WHEN (NEW.type IN (%s) AND %s) OR (OLD.type IN (%s) AND NEW.type NOT IN (%s)) BEGIN %s END"
        indexed_types (finished "NEW") indexed_types indexed_types
        (reindex_sql layout "NEW.id" "NEW.session_id") );
    ( "session_search_message_delete",
      Printf.sprintf "AFTER DELETE ON session_message WHEN OLD.type IN (%s) BEGIN %s END"
        indexed_types (remove_sql layout "OLD.id") );
    ( "session_search_part_insert",
      Printf.sprintf
        "AFTER INSERT ON session_part WHEN NEW.type = 'text' AND %s BEGIN %s END"
        (parent_finished "NEW")
        (reindex_sql layout "NEW.message_id" "NEW.session_id") );
    ( "session_search_part_update",
      Printf.sprintf
        "AFTER UPDATE OF type, data, ordinal ON session_part WHEN (NEW.type = 'text' OR OLD.type = 'text') AND %s BEGIN %s END"
        (parent_finished "NEW")
        (reindex_sql layout "NEW.message_id" "NEW.session_id") );
    ( "session_search_part_delete",
      Printf.sprintf
        "AFTER DELETE ON session_part WHEN OLD.type = 'text' AND EXISTS (SELECT 1 FROM session_v2 AS s WHERE s.id = OLD.session_id) AND %s BEGIN %s END"
        (parent_finished "OLD")
        (reindex_sql layout "OLD.message_id" "OLD.session_id") );
    ( "session_search_session_insert",
      Printf.sprintf
        "AFTER INSERT ON session_v2 WHEN trim(coalesce(NEW.title, '')) <> '' BEGIN %s END"
        (reindex_sql layout "NEW.id" "NEW.id") );
    ( "session_search_session_update",
      Printf.sprintf
        "AFTER UPDATE OF title ON session_v2 WHEN NEW.title IS NOT OLD.title BEGIN %s END"
        (reindex_sql layout "NEW.id" "NEW.id") );
    ( "session_search_session_delete",
      Printf.sprintf "AFTER DELETE ON session_v2 BEGIN %s END"
        (remove_sql layout "OLD.id") );
  ]

let fts_sql name layout =
  match layout with
  | Compact ->
      Printf.sprintf
        "CREATE VIRTUAL TABLE %s USING fts5(%s, content='', contentless_delete=1, %s)"
        name columns tokenizer
  | Text ->
      Printf.sprintf
        "CREATE VIRTUAL TABLE %s USING fts5(%s, content='session_search_document', content_rowid='id', %s)"
        name columns tokenizer

let document_sql = function
  | Compact ->
      "CREATE TABLE session_search_document (id INTEGER PRIMARY KEY, source_id TEXT NOT NULL UNIQUE, session_id TEXT NOT NULL)"
  | Text ->
      Printf.sprintf
        "CREATE TABLE session_search_document (id INTEGER PRIMARY KEY, source_id TEXT NOT NULL UNIQUE, session_id TEXT NOT NULL, %s)"
        columns

let layout_triggers = function
  | Compact -> []
  | Text ->
      [
        ( "session_search_document_insert",
          Printf.sprintf
            "AFTER INSERT ON session_search_document BEGIN INSERT INTO session_search (rowid, %s) VALUES (NEW.id, NEW.title, NEW.summary, NEW.user_text, NEW.assistant_text); END"
            columns );
        ( "session_search_document_delete",
          Printf.sprintf
            "AFTER DELETE ON session_search_document BEGIN INSERT INTO session_search (session_search, rowid, %s) VALUES ('delete', OLD.id, OLD.title, OLD.summary, OLD.user_text, OLD.assistant_text); END"
            columns );
      ]

let expected_objects layout =
  [ "session_search"; "session_search_document"; "session_search_source" ]
  @ List.map fst (source_triggers layout)
  @ List.map fst (layout_triggers layout)

(* --- db helpers over Sqlite_store --- *)

let ( let* ) = Result.bind

let exec db script =
  Result.map_error Sqlite_store.error_to_string (Sqlite_store.exec db script)

let query_rows db columns rest =
  Result.map_error Sqlite_store.error_to_string
    (Sqlite_store.query db columns rest)

let query_one db columns rest =
  Result.map_error Sqlite_store.error_to_string
    (Sqlite_store.query_one db columns rest)

let text = Sqlite_store.sql_text

let immediate db body =
  let* _ = exec db "BEGIN IMMEDIATE;" in
  match body () with
  | Ok _ as ok ->
      let* _ = exec db "COMMIT;" in
      ok
  | Error _ as error ->
      ignore (exec db "ROLLBACK;");
      error

(* --- build state in kv --- *)

let state_to_json state =
  Json.Object
    ([
       ("version", Json.Number (string_of_int state.version));
       ("layout", Json.String (layout_name state.layout));
       ( "status",
         Json.String
           (match state.status with
           | `Building -> "building"
           | `Done -> "done"
           | `Failed -> "failed") );
       ( "phase",
         Json.String
           (match state.phase with `Titles -> "titles" | `Messages -> "messages")
       );
     ]
    @ (match state.after with
      | Some after -> [ ("after", Json.String after) ]
      | None -> [])
    @ [
        ("processed", Json.Number (string_of_int state.processed));
        ("total", Json.Number (string_of_int state.total));
        ("skipped", Json.Number (string_of_int state.skipped));
      ]
    @ match state.error with
      | Some error -> [ ("error", Json.String error) ]
      | None -> [])

let state_of_json = function
  | Json.Object fields -> (
      let int_field name =
        Option.bind (List.assoc_opt name fields) Json.as_int
      in
      let string_field name =
        match List.assoc_opt name fields with
        | Some (Json.String value) -> Some value
        | _ -> None
      in
      match
        ( int_field "version",
          Option.bind (string_field "layout") layout_of_name,
          string_field "status",
          string_field "phase",
          int_field "processed",
          int_field "total",
          int_field "skipped" )
      with
      | ( Some version,
          Some layout,
          Some status,
          Some phase,
          Some processed,
          Some total,
          Some skipped ) ->
          let status =
            match status with
            | "building" -> Some `Building
            | "done" -> Some `Done
            | "failed" -> Some `Failed
            | _ -> None
          in
          let phase =
            match phase with
            | "titles" -> Some `Titles
            | "messages" -> Some `Messages
            | _ -> None
          in
          Option.bind status (fun status ->
              Option.map
                (fun phase ->
                  {
                    version;
                    layout;
                    status;
                    phase;
                    after = string_field "after";
                    processed;
                    total;
                    skipped;
                    error = string_field "error";
                  })
                phase)
      | _ -> None)
  | _ -> None

(* A state this version can't decode still reports its version, so a
   newer index is recognized. *)
let read_state db =
  let* row = query_one db [ "value" ] ("FROM kv WHERE key = " ^ text state_key) in
  Ok
    (match row with
    | Some [ Some value ] -> (
        match Json.parse value with
        | Ok json -> (
            match state_of_json json with
            | Some _ as state -> `State state
            | None -> (
                match Json.find "version" json with
                | Some value -> (
                    match Json.as_int value with
                    | Some version -> `Version version
                    | None -> `None)
                | None -> `None))
        | Error _ -> `None)
    | _ -> `None)

let write_state db state =
  let now = Int64.to_string (Message.now_ms ()) in
  let* _ =
    exec db
      (Printf.sprintf
         "INSERT INTO kv (key, value, time_created, time_updated) VALUES (%s, %s, %s, %s) ON CONFLICT(key) DO UPDATE SET value = excluded.value, time_updated = excluded.time_updated;"
         (text state_key)
         (text (Json.to_string (state_to_json state)))
         now now)
  in
  Ok ()

let current = function
  | `State (Some state) when state.version = version -> Some state
  | _ -> None

let total_count db =
  let* row =
    query_one db
      [ "(SELECT count(*) FROM session_v2) + (SELECT count(*) FROM session_message)" ]
      ""
  in
  Ok
    (match row with
    | Some [ Some count ] -> Option.value (int_of_string_opt count) ~default:0
    | _ -> 0)

(* --- ensure / build --- *)

let object_names db =
  let* rows =
    query_rows db [ "name" ]
      "FROM sqlite_master WHERE name GLOB 'session_search*' AND type IN ('table', 'view', 'trigger')"
  in
  Ok (List.filter_map (function [ name ] -> name | _ -> None) rows)

(* The triggers read sources with the JSON functions, and the index
   must open. Returns why not, if not. *)
let probe db index =
  match
    exec db
      "SELECT json_extract('{\"a\":[1]}', '$.a'), json_valid('{}'), json_type('{}'), (SELECT count(*) FROM json_each('[1]'));"
  with
  | Error reason -> Some reason
  | Ok _ ->
      if not index then None
      else
        match exec db "SELECT rowid FROM session_search WHERE rowid = 0;" with
        | Error reason -> Some reason
        | Ok _ -> None

(* [None] when this SQLite can create the layout's FTS table. *)
let creatable db layout =
  match
    immediate db (fun () ->
        let* _ = exec db (fts_sql "session_search_probe" layout ^ ";") in
        let* _ = exec db "DROP TABLE session_search_probe;" in
        Ok ())
  with
  | Ok () -> None
  | Error reason -> Some reason

let unlink db =
  let* rows =
    query_rows db [ "name" ]
      "FROM sqlite_master WHERE type = 'trigger' AND name GLOB 'session_search*'"
  in
  let* () =
    List.fold_left
      (fun acc row ->
        let* () = acc in
        match row with
        | [ Some name ] ->
            let* _ = exec db ("DROP TRIGGER " ^ name ^ ";") in
            Ok ()
        | _ -> Ok ())
      (Ok ()) rows
  in
  let* _ = exec db "DROP VIEW IF EXISTS session_search_source;" in
  Ok ()

let link db layout =
  let* _ = exec db (source_view ^ ";") in
  List.fold_left
    (fun acc (name, body) ->
      let* () = acc in
      let* _ = exec db (Printf.sprintf "CREATE TRIGGER %s %s;" name body) in
      Ok ())
    (Ok ())
    (layout_triggers layout @ source_triggers layout)

let reset db layout =
  let* () = unlink db in
  let* _ = exec db "DROP TABLE IF EXISTS session_search;" in
  let* _ = exec db "DROP TABLE IF EXISTS session_search_document;" in
  let* _ = exec db (document_sql layout ^ ";") in
  let* _ = exec db (fts_sql "session_search" layout ^ ";") in
  link db layout

(* Creates the index and its triggers, or recreates them when the
   version is older or an object is gone, and starts a build. An
   index from a newer version is left alone. *)
let ensure db =
  let* names = object_names db in
  match probe db (List.mem "session_search" names) with
  | Some reason -> Ok (Unsupported reason)
  | None -> (
      let* before = read_state db in
      match before with
      | `Version newer when newer > version -> Ok Newer
      | `State (Some state) when state.version > version -> Ok Newer
      | _ -> (
          match current before with
          | Some state
            when List.for_all
                   (fun name -> List.mem name names)
                   (expected_objects state.layout) ->
              Ok (Ready state)
          | _ ->
              (* An index this version built keeps its layout while
                 this SQLite can still create it. *)
              let kept =
                match current before with
                | Some state when creatable db state.layout = None ->
                    Some state.layout
                | _ -> None
              in
              let layout =
                match kept with
                | Some layout -> Ok layout
                | None -> (
                    match creatable db Compact with
                    | None -> Ok Compact
                    | Some _ -> (
                        match creatable db Text with
                        | None -> Ok Text
                        | Some reason -> Error reason))
              in
              match layout with
              | Error reason -> Ok (Unsupported reason)
              | Ok layout ->
                  immediate db (fun () ->
                      let* state = read_state db in
                      match state with
                      | `Version newer when newer > version -> Ok Newer
                      | `State (Some state) when state.version > version ->
                          Ok Newer
                      | _ -> (
                          let* present = object_names db in
                          match current state with
                          | Some state
                            when state.layout = layout
                                 && List.for_all
                                      (fun name -> List.mem name present)
                                      (expected_objects layout) ->
                              Ok (Ready state)
                          | _ ->
                              let* () = reset db layout in
                              let* total = total_count db in
                              let next =
                                {
                                  version;
                                  layout;
                                  status = `Building;
                                  phase = `Titles;
                                  after = None;
                                  processed = 0;
                                  total;
                                  skipped = 0;
                                  error = None;
                                }
                              in
                              let* () = write_state db next in
                              Ok (Ready next)))))

(* Bulk-reindexes a batch of sources using bound IN lists on
   source.source_id, so SQLite pushes id = ? into both arms of the
   source view on SQLite < 3.46 as well. *)
let reindex_batch db layout rows =
  let rec chunks acc = function
    | [] -> List.rev acc
    | rows ->
        let rec take n acc = function
          | [] -> (List.rev acc, [])
          | row :: rest ->
              if n = 0 then (List.rev acc, row :: rest)
              else take (n - 1) (row :: acc) rest
        in
        let batch, rest = take chunk_limit [] rows in
        chunks (batch :: acc) rest
  in
  List.fold_left
    (fun acc batch ->
      let* () = acc in
      let ids =
        String.concat ", " (List.map (fun (id, _) -> text id) batch)
      in
      match layout with
      | Text ->
          let* _ =
            exec db
              (Printf.sprintf
                 "DELETE FROM session_search_document WHERE source_id IN (%s);"
                 ids)
          in
          let* _ =
            exec db
              (Printf.sprintf
                 "INSERT INTO session_search_document (source_id, session_id, %s) SELECT source_id, session_id, %s FROM session_search_source WHERE source_id IN (%s);"
                 columns columns ids)
          in
          Ok ()
      | Compact ->
          let values =
            String.concat ", "
              (List.map
                 (fun (id, session) ->
                   Printf.sprintf "(%s, %s)" (text id) (text session))
                 batch)
          in
          let* _ =
            exec db
              (Printf.sprintf
                 "DELETE FROM session_search WHERE rowid IN (SELECT id FROM session_search_document WHERE source_id IN (%s));"
                 ids)
          in
          let* _ =
            exec db
              (Printf.sprintf
                 "DELETE FROM session_search_document WHERE source_id IN (%s);"
                 ids)
          in
          let* _ =
            exec db
              (Printf.sprintf
                 "INSERT INTO session_search_document (source_id, session_id) VALUES %s;"
                 values)
          in
          let* _ =
            exec db
              (Printf.sprintf
                 "INSERT INTO session_search (rowid, %s) SELECT document.id, source.title, source.summary, source.user_text, source.assistant_text FROM session_search_source AS source JOIN session_search_document AS document ON document.source_id = source.source_id WHERE source.source_id IN (%s);"
                 columns ids)
          in
          Ok ())
    (Ok ()) (chunks [] rows)

(* The first message always fits, so a larger one still progresses. *)
let budget rows =
  let rec go picked bytes = function
    | [] -> List.rev picked
    | ((_, _, _, size) as row) :: rest ->
        if picked <> [] && bytes + size > max_chunk_bytes then List.rev picked
        else go (row :: picked) (bytes + size) rest
  in
  go [] 0 rows

(* Indexes the next chunk of the build and advances the cursor in
   the same IMMEDIATE transaction. Titles first (ascending ID is
   newest first), then messages descending, stopping at
   [max_chunk_bytes] of stored rows. [skip] passes the next rows
   without indexing them. *)
let build_chunk db ?(limit = chunk_limit) ?(skip = false) () =
  immediate db (fun () ->
      let* raw = read_state db in
      match current raw with
      | Some state when state.status = `Building ->
          let counted visited =
            if skip then
              {
                state with
                processed = state.processed + visited;
                skipped = state.skipped + visited;
              }
            else { state with processed = state.processed + visited }
          in
          (match state.phase with
          | `Titles ->
              let after =
                match state.after with
                | None -> "1 = 1"
                | Some after -> "id > " ^ text after
              in
              let* rows =
                query_rows db [ "id" ]
                  (Printf.sprintf "FROM session_v2 WHERE %s ORDER BY id LIMIT %d"
                     after limit)
              in
              let ids = List.filter_map (function [ id ] -> id | _ -> None) rows in
              let* () =
                if ids <> [] && not skip then
                  reindex_batch db state.layout
                    (List.map (fun id -> (id, id)) ids)
                else Ok ()
              in
              let next = counted (List.length ids) in
              let next =
                if List.length ids < limit then
                  { next with phase = `Messages; after = None }
                else
                  {
                    next with
                    after =
                      (match List.rev ids with last :: _ -> Some last | [] -> None);
                  }
              in
              let* () = write_state db next in
              Ok false
          | `Messages ->
              (* octet_length needs SQLite 3.43+, like compact. *)
              let size =
                match state.layout with Compact -> "octet_length" | Text -> "length"
              in
              let before =
                match state.after with
                | None -> "1 = 1"
                | Some after -> "id < " ^ text after
              in
              let* rows =
                query_rows db
                  [
                    "message.id";
                    "message.session_id";
                    Printf.sprintf
                      "CASE WHEN message.type IN (%s) THEN 1 ELSE 0 END"
                      indexed_types;
                    Printf.sprintf
                      "CASE WHEN message.type IN (%s) THEN %s(message.data) + coalesce((SELECT sum(%s(part.data)) FROM session_part AS part WHERE part.message_id = message.id), 0) ELSE 0 END"
                      indexed_types size size;
                  ]
                  (Printf.sprintf
                     "FROM session_message AS message WHERE %s ORDER BY message.id DESC LIMIT %d"
                     before limit)
              in
              let candidates =
                List.filter_map
                  (function
                    | [ Some id; Some session; Some indexed; Some bytes ] ->
                        Some
                          ( id,
                            session,
                            indexed = "1",
                            Option.value (int_of_string_opt bytes) ~default:0 )
                    | _ -> None)
                  rows
              in
              let picked = budget candidates in
              let indexed =
                List.filter_map
                  (fun (id, session, is_indexed, _) ->
                    if is_indexed then Some (id, session) else None)
                  picked
              in
              let* () =
                if indexed <> [] && not skip then
                  reindex_batch db state.layout indexed
                else Ok ()
              in
              let last =
                match List.rev picked with
                | (id, _, _, _) :: _ -> Some id
                | [] -> None
              in
              let done_ =
                last = None
                || (List.length candidates < limit
                   && List.length picked = List.length candidates)
              in
              let next = counted (List.length picked) in
              let next =
                if done_ then { next with status = `Done }
                else { next with after = last }
              in
              let* () = write_state db next in
              Ok done_)
      | _ -> Ok true)

(* Marks the build failed for this version, so it is not retried
   until the version changes or [retry]. *)
let fail db error =
  immediate db (fun () ->
      let* raw = read_state db in
      match current raw with
      | Some state when state.status = `Building ->
          write_state db { state with status = `Failed; error = Some error }
      | _ -> Ok ())

(* Restarts a failed build from the beginning. *)
let retry db =
  immediate db (fun () ->
      let* raw = read_state db in
      match current raw with
      | Some state when state.status = `Failed ->
          write_state db
            {
              state with
              status = `Building;
              phase = `Titles;
              after = None;
              processed = 0;
              skipped = 0;
              error = None;
            }
      | _ -> Ok ())

let state db =
  let* raw = read_state db in
  Ok (current raw)

(* Drives [ensure] + [build_chunk] to completion (the search-build
   loop): busy/locked waits, a failing chunk is skipped once, then
   the build is marked failed. *)
let build_all db =
  match ensure db with
  | Error _ as error -> error
  | Ok (Unsupported reason) -> Error reason
  | Ok Newer -> Ok ()
  | Ok (Ready state) ->
      if state.status <> `Building then Ok ()
      else
        let rec go skipped =
          match build_chunk db ~skip:skipped () with
          | Ok true -> Ok ()
          | Ok false -> go false
          | Error message ->
              if skipped then
                let* () = fail db message in
                Error message
              else go true
        in
        go false

(* --- query (search.ts) --- *)

let clamp value low high = min high (max low value)

let format_time ms =
  let tm = Unix.gmtime (Int64.to_float ms /. 1000.) in
  Printf.sprintf "%04d-%02d-%02d %02d:%02d" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min

let normalize_dir directory =
  let trimmed =
    let rec trim_left i =
      if i < String.length directory
         && (directory.[i] = ' ' || directory.[i] = '\t'
            || directory.[i] = '\n' || directory.[i] = '\r')
      then trim_left (i + 1)
      else i
    in
    let rec trim_right i =
      if i > 0
         && (directory.[i - 1] = ' ' || directory.[i - 1] = '\t'
            || directory.[i - 1] = '\n' || directory.[i - 1] = '\r')
      then trim_right (i - 1)
      else i
    in
    let start = trim_left 0 in
    let stop = trim_right (String.length directory) in
    if stop <= start then "" else String.sub directory start (stop - start)
  in
  let slashed = String.map (fun c -> if c = '\\' then '/' else c) trimmed in
  let rec strip value =
    if String.length value > 0 && value.[String.length value - 1] = '/' then
      strip (String.sub value 0 (String.length value - 1))
    else value
  in
  let stripped = strip slashed in
  if stripped = "" then "/" else stripped

let escape_like value =
  value |> fun v -> replace_all v "\\" "\\\\" |> fun v ->
  replace_all v "%" "\\%" |> fun v -> replace_all v "_" "\\_"

(* Session filter conditions over session_v2 (aliased by the caller
   through [prefix], "" or "session_v2."). *)
let session_conditions ~prefix ?session_id ?project_id ?directory ~subagents () =
  let conditions = ref [] in
  (match session_id with
  | Some id -> conditions := (prefix ^ "id = " ^ text id) :: !conditions
  | None -> ());
  (match project_id with
  | Some id -> conditions := (prefix ^ "project_id = " ^ text id) :: !conditions
  | None -> ());
  (match directory with
  | Some directory ->
      let dir = normalize_dir directory in
      let pattern = if dir = "/" then "/%" else escape_like dir ^ "/%" in
      conditions :=
        Printf.sprintf "(%sdirectory = %s OR %sdirectory LIKE %s ESCAPE '\\')"
          prefix (text dir) prefix (text pattern)
        :: !conditions
  | None -> ());
  if not subagents then
    conditions := (prefix ^ "parent_id IS NULL") :: !conditions;
  List.rev !conditions

let summary_of_row = function
  | [ Some id; title; Some directory; Some created; Some updated; parent ] ->
      let title =
        match title with Some title when title <> "" -> title | _ -> "(untitled)"
      in
      Some
        (Json.Object
           ([
              ("sessionID", Json.String id);
              ("title", Json.String title);
              ("directory", Json.String directory);
              ( "created",
                Json.String
                  (format_time
                     (Option.value (Int64.of_string_opt created) ~default:0L)) );
              ( "updated",
                Json.String
                  (format_time
                     (Option.value (Int64.of_string_opt updated) ~default:0L)) );
            ]
           @ match parent with
             | Some parent -> [ ("parentID", Json.String parent) ]
             | None -> []))
  | _ -> None

let summary_columns prefix =
  [
    prefix ^ "id";
    prefix ^ "title";
    prefix ^ "directory";
    prefix ^ "time_created";
    prefix ^ "time_updated";
    prefix ^ "parent_id";
  ]

type input = {
  query : string option;
  project_id : string option;
  session_id : string option;
  directory : string option;
  subagents : bool option;
  limit : int option;
  offset : int option;
}

let list_sessions db input =
  let limit = clamp (Option.value input.limit ~default:20) 1 100 in
  let offset = max 0 (Option.value input.offset ~default:0) in
  let conditions =
    session_conditions ~prefix:"" ?session_id:input.session_id
      ?project_id:(if input.session_id <> None then None else input.project_id)
      ?directory:input.directory
      ~subagents:
        (if input.session_id <> None then true
         else Option.value input.subagents ~default:false)
      ()
  in
  let where =
    if conditions = [] then ""
    else "WHERE " ^ String.concat " AND " conditions ^ " "
  in
  let* rows =
    query_rows db (summary_columns "")
      (Printf.sprintf
         "FROM session_v2 %sORDER BY time_updated DESC, id DESC LIMIT %d OFFSET %d"
         where (limit + 1) offset)
  in
  let summaries = List.filter_map summary_of_row rows in
  let page = List.filteri (fun i _ -> i < limit) summaries in
  Ok
    (Json.Object
       [
         ( "sessions", Json.Array page );
         ( "next",
           if List.length rows > limit then
             Json.Number (string_of_int (offset + limit))
           else Json.Null );
       ])

(* --- snippet terms --- *)

(* UTF-8 decode to code points with byte offsets. *)
let codepoints text =
  let points = ref [] in
  let i = ref 0 in
  let n = String.length text in
  while !i < n do
    let b = Char.code text.[!i] in
    let len, cp =
      if b < 0x80 then (1, b)
      else if b < 0xe0 && !i + 1 < n then
        (2, ((b land 0x1f) lsl 6) lor (Char.code text.[!i + 1] land 0x3f))
      else if b < 0xf0 && !i + 2 < n then
        ( 3,
          ((b land 0x0f) lsl 12)
          lor ((Char.code text.[!i + 1] land 0x3f) lsl 6)
          lor (Char.code text.[!i + 2] land 0x3f) )
      else if !i + 3 < n then
        ( 4,
          ((b land 0x07) lsl 18)
          lor ((Char.code text.[!i + 1] land 0x3f) lsl 12)
          lor ((Char.code text.[!i + 2] land 0x3f) lsl 6)
          lor (Char.code text.[!i + 3] land 0x3f) )
      else (1, b)
    in
    points := (!i, len, cp) :: !points;
    i := !i + len
  done;
  List.rev !points

let is_letter_or_number cp =
  (cp >= 0x30 && cp <= 0x39)
  || (cp >= 0x41 && cp <= 0x5a)
  || (cp >= 0x61 && cp <= 0x7a)
  || cp >= 0xc0

(* Diacritic stripping for the common Latin-1 / Latin Extended-A
   range (NFD + \p{Diacritic} in the original); combining marks are
   dropped. *)
let strip_diacritic cp =
  if cp >= 0x300 && cp <= 0x36f then None
  else if cp >= 0xc0 && cp <= 0xc5 then Some 'a'
  else if cp = 0xc6 then Some 'a'
  else if cp = 0xc7 then Some 'c'
  else if cp >= 0xc8 && cp <= 0xcb then Some 'e'
  else if cp >= 0xcc && cp <= 0xcf then Some 'i'
  else if cp >= 0xd2 && cp <= 0xd6 then Some 'o'
  else if cp >= 0xd9 && cp <= 0xdc then Some 'u'
  else if cp = 0xdd then Some 'y'
  else if cp >= 0xe0 && cp <= 0xe5 then Some 'a'
  else if cp = 0xe6 then Some 'a'
  else if cp = 0xe7 then Some 'c'
  else if cp >= 0xe8 && cp <= 0xeb then Some 'e'
  else if cp >= 0xec && cp <= 0xef then Some 'i'
  else if cp >= 0xf2 && cp <= 0xf6 then Some 'o'
  else if cp >= 0xf9 && cp <= 0xfc then Some 'u'
  else if cp = 0xfd || cp = 0xff then Some 'y'
  else if cp = 0xf1 then Some 'n'
  else if cp = 0xd1 then Some 'n'
  else None

(* foldText + NFD diacritic strip + lowercase, keeping a map back to
   original byte offsets. ASCII '^' and '`' are Diacritic and go. *)
let normalize_with_offsets value =
  let folded = fold_text value in
  let buffer = Buffer.create (String.length folded) in
  let offsets = ref [] in
  List.iter
    (fun (offset, len, cp) ->
      if cp < 128 then (
        if cp <> 94 && cp <> 96 then (
          Buffer.add_char buffer (Char.lowercase_ascii (Char.chr cp));
          offsets := offset :: !offsets))
      else
        match strip_diacritic cp with
        | Some ascii ->
            Buffer.add_char buffer ascii;
            offsets := offset :: !offsets
        | None ->
            if cp >= 0x300 && cp <= 0x36f then ()
            else (
              Buffer.add_substring buffer folded offset len;
              for _ = 1 to len do
                offsets := offset :: !offsets
              done))
    (codepoints folded);
  (Buffer.contents buffer, Array.of_list (List.rev !offsets))

let normalize_text value = fst (normalize_with_offsets value)

let parse_snippet_terms query =
  let normalized = normalize_text query in
  let terms = ref [] in
  let current = Buffer.create 16 in
  let flush () =
    if Buffer.length current > 0 then (
      let term = Buffer.contents current in
      Buffer.clear current;
      if term <> "and" && term <> "or" && term <> "not"
         && not (List.mem term !terms)
      then terms := term :: !terms)
  in
  List.iter
    (fun (offset, len, cp) ->
      if is_letter_or_number cp then
        Buffer.add_substring current normalized offset len
      else flush ())
    (codepoints normalized);
  flush ();
  List.sort
    (fun a b -> compare (String.length b) (String.length a))
    !terms

(* Strips common English inflection suffixes (including doubled
   consonants like running -> run) for snippet centering. *)
let stem_prefix term =
  let suffixes =
    [ "ies"; "ing"; "ed"; "es"; "s"; "ly"; "er"; "est"; "tion"; "ment"; "ness" ]
  in
  let stripped =
    match
      List.find_opt
        (fun suffix ->
          String.length term > String.length suffix
          && String.sub term
               (String.length term - String.length suffix)
               (String.length suffix)
             = suffix
          && String.length term - String.length suffix >= 3)
        suffixes
    with
    | Some suffix ->
        String.sub term 0 (String.length term - String.length suffix)
    | None -> term
  in
  let base =
    let length = String.length stripped in
    if length >= 4 then
      let last = stripped.[length - 1] in
      if
        last = stripped.[length - 2]
        && String.contains "bcdfghjklmnpqrstvwxyz" last
      then String.sub stripped 0 (length - 1)
      else stripped
    else stripped
  in
  String.sub base 0 (max 3 (String.length base) |> min (String.length base))

let make_snippet text terms =
  let normalized, offsets = normalize_with_offsets text in
  let find term =
    let rec go i =
      if i + String.length term > String.length normalized then None
      else if String.sub normalized i (String.length term) = term then Some i
      else go (i + 1)
    in
    if term = "" then None else go 0
  in
  let exact = List.find_map find terms in
  let at =
    match exact with
    | Some _ as at -> at
    | None -> List.find_map (fun term -> find (stem_prefix term)) terms
  in
  let origin =
    match at with
    | Some index when index < Array.length offsets -> offsets.(index)
    | _ -> 0
  in
  (* Context is in characters in the original; byte offsets here,
     snapped to code-point boundaries. *)
  let start = max 0 (origin - snippet_context) in
  let start =
    let rec snap i =
      if i < String.length text && Char.code text.[i] land 0xc0 = 0x80 then
        snap (i + 1)
      else i
    in
    snap start
  in
  let stop = min (String.length text) (origin + snippet_context) in
  let stop =
    let rec snap i =
      if i > start && i < String.length text
         && Char.code text.[i] land 0xc0 = 0x80
      then snap (i - 1)
      else i
    in
    snap stop
  in
  let body = String.sub text start (stop - start) in
  let body =
    let buffer = Buffer.create (String.length body) in
    let pending_space = ref false in
    String.iter
      (fun c ->
        if c = ' ' || c = '\t' || c = '\n' || c = '\r' then
          pending_space := Buffer.length buffer > 0
        else (
          if !pending_space then Buffer.add_char buffer ' ';
          pending_space := false;
          Buffer.add_char buffer c))
      body;
    Buffer.contents buffer
  in
  (if start > 0 then "…" else "") ^ body
  ^ if stop < String.length text then "…" else ""

let has_fts_syntax query =
  String.contains query '"' || String.contains query '*'
  ||
  let words =
    String.split_on_char ' ' query
    |> List.concat_map (String.split_on_char '\t')
  in
  List.exists (fun word -> word = "AND" || word = "OR" || word = "NOT") words

let plain_or_query folded =
  let terms =
    String.split_on_char ' ' folded
    |> List.concat_map (fun part -> String.split_on_char '\t' part)
    |> List.concat_map (fun part -> String.split_on_char '\n' part)
    |> List.filter_map (fun raw ->
           let cleaned = replace_all raw "\"" "" in
           if
             List.exists
               (fun (_, _, cp) -> is_letter_or_number cp)
               (codepoints cleaned)
           then Some ("\"" ^ cleaned ^ "\"")
           else None)
  in
  if terms = [] then None else Some (String.concat " OR " terms)

let trim_query query =
  let rec left i =
    if i < String.length query
       && (query.[i] = ' ' || query.[i] = '\t' || query.[i] = '\n'
          || query.[i] = '\r')
    then left (i + 1)
    else i
  in
  let rec right i =
    if i > 0
       && (query.[i - 1] = ' ' || query.[i - 1] = '\t' || query.[i - 1] = '\n'
          || query.[i - 1] = '\r')
    then right (i - 1)
    else i
  in
  let start = left 0 in
  let stop = right (String.length query) in
  if stop <= start then "" else String.sub query start (stop - start)

(* Indexed text of one message row, as extractIndexedText: user
   text, completed compaction summary, assistant text parts. *)
let extract_indexed_text type_ data =
  let cap value =
    if String.length value > max_text then String.sub value 0 max_text
    else value
  in
  match Json.parse data with
  | Error _ -> ""
  | Ok json -> (
      match type_ with
      | "user" -> (
          match Json.find "text" json with
          | Some (Json.String text) -> cap text
          | _ -> "")
      | "compaction" -> (
          match (Json.find "status" json, Json.find "summary" json) with
          | Some (Json.String "completed"), Some (Json.String summary) ->
              cap summary
          | _ -> "")
      | "assistant" -> (
          match Json.find "content" json with
          | Some (Json.Array parts) ->
              parts
              |> List.filter_map (fun part ->
                     match (Json.find "type" part, Json.find "text" part) with
                     | Some (Json.String "text"), Some (Json.String text)
                       when trim_query text <> "" ->
                         Some (cap text)
                     | _ -> None)
              |> String.concat "\n\n" |> cap
          | _ -> "")
      | _ -> "")

let search_sessions db input query =
  let folded = fold_text query in
  match plain_or_query folded with
  | None -> Ok (Json.Object [ ("results", Json.Array []) ])
  | Some fallback ->
      let limit = clamp (Option.value input.limit ~default:5) 1 20 in
      let hit_limit = min 400 (max 100 (limit * 20)) in
      let filters =
        session_conditions ~prefix:"session_v2." ?session_id:input.session_id
          ?project_id:
            (if input.session_id <> None then None else input.project_id)
          ?directory:input.directory
          ~subagents:
            (if input.session_id <> None then true
             else Option.value input.subagents ~default:true)
          ()
      in
      let run_match expression =
        query_rows db
          [ "d.source_id"; "d.session_id"; "bm25(session_search, 3.0, 2.0, 1.5, 1.0)" ]
          (Printf.sprintf
             "FROM session_search JOIN session_search_document AS d ON d.id = session_search.rowid JOIN session_v2 ON session_v2.id = d.session_id WHERE session_search MATCH %s%s ORDER BY bm25(session_search, 3.0, 2.0, 1.5, 1.0) LIMIT %d"
             (text expression)
             (if filters = [] then ""
              else " AND " ^ String.concat " AND " filters)
             hit_limit)
      in
      let raw = if has_fts_syntax folded then folded else fallback in
      let hits =
        match run_match raw with
        | Ok _ as ok -> ok
        | Error _ ->
            if raw <> fallback then
              match run_match fallback with
              | Ok _ as ok -> ok
              | Error _ -> Error index_unavailable
            else Error index_unavailable
      in
      let* hits = hits in
      (* Group by session in bm25 order, at most [limit] sessions and
         [max_matches_per_session] sources each. *)
      let grouped = ref [] in
      List.iter
        (function
          | [ Some source; Some session; _ ] -> (
              match List.assoc_opt session !grouped with
              | Some sources ->
                  if
                    List.length !sources < max_matches_per_session
                    && not (List.mem source !sources)
                  then sources := !sources @ [ source ]
              | None ->
                  if List.length !grouped < limit then
                    grouped := !grouped @ [ (session, ref [ source ]) ])
          | _ -> ())
        hits;
      if !grouped = [] then Ok (Json.Object [ ("results", Json.Array []) ])
      else
        let session_ids = List.map fst !grouped in
        let in_list ids = String.concat ", " (List.map text ids) in
        let* session_rows =
          query_rows db (summary_columns "")
            (Printf.sprintf "FROM session_v2 WHERE id IN (%s)"
               (in_list session_ids))
        in
        let session_map =
          List.filter_map
            (fun row ->
              match (row, summary_of_row row) with
              | [ Some id; title; _; created; _; _ ], Some summary ->
                  Some (id, (summary, title, created))
              | _ -> None)
            session_rows
        in
        let message_ids =
          List.concat_map
            (fun (session, sources) ->
              List.filter (fun source -> source <> session) !sources)
            !grouped
        in
        let* message_rows =
          if message_ids = [] then Ok []
          else
            query_rows db
              [ "id"; "type"; "time_created"; "data" ]
              (Printf.sprintf "FROM session_message WHERE id IN (%s)"
                 (in_list message_ids))
        in
        let message_map =
          List.filter_map
            (function
              | [ Some id; Some type_; Some created; Some data ] ->
                  Some (id, (type_, created, data))
              | _ -> None)
            message_rows
        in
        let terms = parse_snippet_terms query in
        let results =
          List.filter_map
            (fun (session_id, sources) ->
              match List.assoc_opt session_id session_map with
              | None -> None
              | Some (summary, title, created) ->
                  let matches =
                    List.filter_map
                      (fun source ->
                        if source = session_id then
                          match title with
                          | Some title when title <> "" ->
                              Some
                                (Json.Object
                                   [
                                     ("type", Json.String "title");
                                     ( "time",
                                       Json.String
                                         (format_time
                                            (Option.value
                                               (Option.bind created
                                                  Int64.of_string_opt)
                                               ~default:0L)) );
                                     ( "snippet",
                                       Json.String (make_snippet title terms) );
                                   ])
                          | _ -> None
                        else
                          match List.assoc_opt source message_map with
                          | None -> None
                          | Some (type_, created, data) ->
                              let text = extract_indexed_text type_ data in
                              if text = "" then None
                              else
                                Some
                                  (Json.Object
                                     [
                                       ("messageID", Json.String source);
                                       ("type", Json.String type_);
                                       ( "time",
                                         Json.String
                                           (format_time
                                              (Option.value
                                                 (Int64.of_string_opt created)
                                                 ~default:0L)) );
                                       ( "snippet",
                                         Json.String (make_snippet text terms)
                                       );
                                     ]))
                      !sources
                  in
                  if matches = [] then None
                  else
                    match summary with
                    | Json.Object fields ->
                        Some
                          (Json.Object
                             (fields @ [ ("matches", Json.Array matches) ]))
                    | other -> Some other)
            !grouped
        in
        Ok (Json.Object [ ("results", Json.Array results) ])

(* SessionSearch.search: empty query lists sessions, otherwise FTS. *)
let search db input =
  match input.query with
  | None -> list_sessions db input
  | Some query ->
      let query = trim_query query in
      if query = "" then list_sessions db input
      else search_sessions db input query
