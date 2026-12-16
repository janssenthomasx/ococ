(* Database migrations, mirroring opencode's migration runner and
   bodies: packages/core/src/database/migration.ts (applyOnly) and
   the 78 files under packages/core/src/database/migration/, in
   migration.gen.ts order.

   Declarative migrations carry their SQL statements verbatim.
   Imperative ones (workspace-name, session-metadata, loose_psylocke,
   import_legacy_credentials, blob_catalog, blob_hash,
   blob_hash_cleanup, session_asset) reimplement their [up] logic,
   including the filesystem parts under the data directory
   (auth.json, blobs/).

   [apply] is migration.ts applyOnly: create the [migration]
   journal if needed, seed it once from a legacy Drizzle journal
   ([__drizzle_migrations], named or timestamp-prefixed) when the
   journal is empty, then run each uncompleted migration in its own
   transaction, inserting its journal row in the same transaction.
   [foreignKeys: false] migrations run with PRAGMA foreign_keys = OFF
   around the transaction (the non-native-transaction path; this
   replica's sqlite3 CLI connection is not a Durable Object).
   Completed ids unknown to this build are ignored, as in the
   original. A failing migration propagates its error and stops the
   run; its transaction is rolled back and no journal row is
   written, so the next open retries it.

   Fresh-database bootstrap (schema.gen + journal pre-marked) stays
   in Store_wiring, as does the "not empty and has no session table"
   refusal from migration.ts apply. *)

type ctx = { db : Sqlite_store.t; data_dir : string }

type body =
  | Statements of string list
  | Imperative of (ctx -> (unit, Sqlite_store.error) result)

type migration = { id : string; foreign_keys : bool; body : body }

let ( let* ) = Result.bind

let exec ctx script =
  (* Declarative statements are executed individually by the
     original and some carry no trailing semicolon; terminate them
     so the connection's sentinel query stays a separate statement.
     CREATE TABLE/INDEX are made idempotent: a database bootstrapped
     with the full current schema (schema.gen) already carries the
     tables a rerun migration would create. *)
  let script =
    let replace_all needle replacement text =
      let n = String.length needle in
      let buf = Buffer.create (String.length text) in
      let rec go i =
        if i + n <= String.length text && String.sub text i n = needle then begin
          Buffer.add_string buf replacement;
          go (i + n)
        end
        else if i < String.length text then begin
          Buffer.add_char buf text.[i];
          go (i + 1)
        end
      in
      go 0;
      Buffer.contents buf
    in
    script
    |> replace_all "CREATE TABLE `" "CREATE TABLE IF NOT EXISTS `"
    |> replace_all "CREATE INDEX `" "CREATE INDEX IF NOT EXISTS `"
    |> replace_all "CREATE UNIQUE INDEX `" "CREATE UNIQUE INDEX IF NOT EXISTS `"
  in
  let trimmed = String.trim script in
  let script =
    if trimmed = "" || trimmed.[String.length trimmed - 1] = ';' then
      script
    else script ^ ";"
  in
  let* _ = Sqlite_store.exec ctx.db script in
  Ok ()

let query ctx columns rest = Sqlite_store.query ctx.db columns rest

let query_one ctx columns rest = Sqlite_store.query_one ctx.db columns rest

let exists_row ctx columns rest =
  let* row = query_one ctx columns rest in
  Ok (Option.is_some row)

let run_statements ctx statements =
  List.fold_left
    (fun acc statement ->
      let* () = acc in
      exec ctx statement)
    (Ok ()) statements

let table_columns ctx table =
  let* rows =
    query ctx [ "name" ]
      ("FROM pragma_table_info(" ^ Sqlite_store.sql_text table ^ ")")
  in
  Ok (List.filter_map (function [ Some name ] -> Some name | _ -> None) rows)

(* --- 20260410174513_workspace-name (foreignKeys: false) ------------------- *)

let workspace_name ctx =
  let* columns = table_columns ctx "workspace" in
  let name = if List.mem "name" columns then "`name`" else "''" in
  run_statements ctx
    [
      {|
        CREATE TABLE `__new_workspace` (
          `id` text PRIMARY KEY,
          `type` text NOT NULL,
          `name` text DEFAULT '' NOT NULL,
          `branch` text,
          `directory` text,
          `extra` text,
          `project_id` text NOT NULL,
          CONSTRAINT `fk_workspace_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |};
      "INSERT INTO `__new_workspace`(`id`, `type`, `branch`, `name`, \
       `directory`, `extra`, `project_id`) SELECT `id`, `type`, \
       `branch`, "
      ^ name
      ^ ", `directory`, `extra`, `project_id` FROM `workspace`;";
      "DROP TABLE `workspace`;";
      "ALTER TABLE `__new_workspace` RENAME TO `workspace`;";
    ]

(* --- 20260511173437_session-metadata --------------------------------------- *)

let session_metadata ctx =
  (* This column briefly shipped again under 20260530232709_lovely_romulus. *)
  let* columns = table_columns ctx "session" in
  if List.mem "metadata" columns then Ok ()
  else exec ctx "ALTER TABLE `session` ADD `metadata` text;"

(* --- 20260804233008_loose_psylocke ------------------------------------------ *)

let loose_psylocke ctx =
  let previous_v2_marker = "20260730195856_optional_session_title" in
  let* marker =
    exists_row ctx [ "id" ]
      ("FROM migration WHERE id = " ^ Sqlite_store.sql_text previous_v2_marker)
  in
  if marker then
    (* This marker identifies the completed pre-split V2 lineage. Its
       V2 tables are canonical, so rename them in place instead of
       replaying the V1 squash. *)
    let* v1_only =
      exists_row ctx [ "1" ]
        "FROM message WHERE NOT EXISTS (SELECT 1 FROM session_message \
         WHERE session_message.session_id = message.session_id) LIMIT 1"
    in
    if v1_only then
      Error
        (Sqlite_store.Sqlite_error
           "Previous V2 database contains V1-only session history")
    else
      run_statements ctx
        [
          "DROP INDEX IF EXISTS `session_project_idx`;";
          "DROP INDEX IF EXISTS `session_workspace_idx`;";
          "DROP INDEX IF EXISTS `session_parent_idx`;";
          "DROP INDEX IF EXISTS `session_time_suspended_idx`;";
          "ALTER TABLE `session` RENAME TO `session_v2`;";
          "CREATE INDEX `session_v2_project_idx` ON `session_v2` \
           (`project_id`);";
          "CREATE INDEX `session_v2_workspace_idx` ON `session_v2` \
           (`workspace_id`);";
          "CREATE INDEX `session_v2_parent_idx` ON `session_v2` \
           (`parent_id`);";
          "CREATE INDEX `session_v2_time_suspended_idx` ON \
           `session_v2` (`time_suspended`) WHERE \
           \"session_v2\".\"time_suspended\" is not null;";
          "DROP TABLE IF EXISTS `data_migration`;";
          "DROP TABLE IF EXISTS `session_context_epoch`;";
          "DROP TABLE IF EXISTS `session_input`;";
        ]
  else
    let* () =
      run_statements ctx
        [
          {|
        CREATE TABLE IF NOT EXISTS `kv` (
          `key` text PRIMARY KEY,
          `value` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL
        );
      |};
          {|
        CREATE TABLE IF NOT EXISTS `instruction_blob` (
          `hash` text PRIMARY KEY,
          `value` text
        );
      |};
          {|
        CREATE TABLE IF NOT EXISTS `instruction_entry` (
          `session_id` text NOT NULL,
          `key` text NOT NULL,
          `value` text,
          `removed` integer DEFAULT false NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `instruction_entry_pk` PRIMARY KEY(`session_id`, `key`),
          CONSTRAINT `fk_instruction_entry_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
        );
      |};
          {|
        CREATE TABLE IF NOT EXISTS `instruction_state` (
          `session_id` text PRIMARY KEY,
          `epoch_start` integer NOT NULL,
          `through_seq` integer NOT NULL,
          `initial_values` text NOT NULL,
          `current_values` text NOT NULL,
          CONSTRAINT `fk_instruction_state_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
        );
      |};
          {|
        CREATE TABLE IF NOT EXISTS `session_pending` (
          `id` text PRIMARY KEY,
          `session_id` text NOT NULL,
          `type` text NOT NULL,
          `data` text NOT NULL,
          `delivery` text,
          `admitted_seq` integer NOT NULL,
          `time_created` integer NOT NULL,
          CONSTRAINT `fk_session_pending_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
        );
      |};
          {|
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
          `time_compacting` integer,
          `time_archived` integer,
          `time_suspended` integer,
          CONSTRAINT `fk_session_v2_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |};
          "ALTER TABLE `event` ADD `created` integer DEFAULT 0 NOT NULL;";
          {|
        CREATE TABLE IF NOT EXISTS `__new_session_message` (
          `id` text PRIMARY KEY,
          `session_id` text NOT NULL,
          `type` text NOT NULL,
          `seq` integer NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          `data` text NOT NULL,
          CONSTRAINT `fk_session_message_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
        );
      |};
        ]
    in
    (* V1's /api/session wrote directly to session_message. Unlike
       legacy projections, these rows have no message/part source to
       replay after the foreign key changes. *)
    let* has_message =
      exists_row ctx [ "1" ] "FROM session_message LIMIT 1"
    in
    let* () =
      if has_message then
        run_statements ctx
          [
            "CREATE TABLE migration_v1_api_message AS SELECT id, \
             session_id, type, seq, time_created, time_updated, data \
             FROM session_message AS m WHERE NOT EXISTS (SELECT 1 FROM \
             message WHERE session_id = m.session_id)";
            "CREATE INDEX migration_v1_api_message_idx ON \
             migration_v1_api_message(session_id, seq)";
          ]
      else Ok ()
    in
    run_statements ctx
      [
        "DROP TABLE `session_message`;";
        "ALTER TABLE `__new_session_message` RENAME TO \
         `session_message`;";
        "CREATE UNIQUE INDEX `session_message_session_seq_idx` ON \
         `session_message` (`session_id`,`seq`);";
        "CREATE INDEX `session_message_session_type_seq_idx` ON \
         `session_message` (`session_id`,`type`,`seq`);";
        "CREATE INDEX `session_message_session_time_created_id_idx` ON \
         `session_message` (`session_id`,`time_created`,`id`);";
        "CREATE INDEX `session_message_time_created_idx` ON \
         `session_message` (`time_created`);";
        "CREATE INDEX `session_pending_session_delivery_seq_idx` ON \
         `session_pending` (`session_id`,`delivery`,`admitted_seq`);";
        "CREATE UNIQUE INDEX `session_pending_session_compaction_idx` \
         ON `session_pending` (`session_id`) WHERE \
         \"session_pending\".\"type\" = 'compaction';";
        "CREATE UNIQUE INDEX `session_pending_session_admitted_seq_idx` \
         ON `session_pending` (`session_id`,`admitted_seq`);";
        "CREATE INDEX `session_v2_project_idx` ON `session_v2` \
         (`project_id`);";
        "CREATE INDEX `session_v2_workspace_idx` ON `session_v2` \
         (`workspace_id`);";
        "CREATE INDEX `session_v2_parent_idx` ON `session_v2` \
         (`parent_id`);";
        "CREATE INDEX `session_v2_time_suspended_idx` ON `session_v2` \
         (`time_suspended`) WHERE \"session_v2\".\"time_suspended\" is \
         not null;";
        "DROP TABLE `data_migration`;";
        "DROP TABLE `session_context_epoch`;";
        "DROP TABLE `session_input`;";
      ]

(* --- 20260805200742_import_legacy_credentials ------------------------------- *)

let wellknown_sources_key = "wellknown:sources"

let read_file_opt path =
  try
    let ic = open_in_bin path in
    let content =
      Fun.protect
        ~finally:(fun () -> close_in_noerr ic)
        (fun () -> really_input_string ic (in_channel_length ic))
    in
    Some content
  with Sys_error _ | End_of_file -> None

(* Legacy auth.json value shapes (LegacyOAuth / LegacyKey /
   LegacyWellKnown in the migration file). Anything else is skipped. *)
type legacy_value =
  | Legacy_oauth of {
      refresh : string;
      access : string;
      expires : int;
      account_id : string option;
      enterprise_url : string option;
    }
  | Legacy_key of { key : string; metadata : (string * string) list option }
  | Legacy_wellknown of { key : string; token : string }

let legacy_value_of_json = function
  | Json.Object fields -> (
      let string_field name =
        match Json.find name (Json.Object fields) with
        | Some (Json.String value) -> Some value
        | _ -> None
      in
      let optional_string_field name =
        match Json.find name (Json.Object fields) with
        | None -> Some None
        | Some (Json.String value) -> Some (Some value)
        | Some _ -> None
      in
      match string_field "type" with
      | Some "oauth" -> (
          match
            ( string_field "refresh",
              string_field "access",
              Json.find "expires" (Json.Object fields),
              optional_string_field "accountId",
              optional_string_field "enterpriseUrl" )
          with
          | ( Some refresh,
              Some access,
              Some expires_json,
              Some account_id,
              Some enterprise_url ) -> (
              match Json.as_int expires_json with
              | Some expires when expires >= 0 ->
                  Some
                    (Legacy_oauth
                       { refresh; access; expires; account_id; enterprise_url })
              | _ -> None)
          | _ -> None)
      | Some "api" -> (
          let metadata =
            match Json.find "metadata" (Json.Object fields) with
            | None -> Some None
            | Some (Json.Object entries) ->
                let rec collect acc = function
                  | [] -> Some (Some (List.rev acc))
                  | (name, Json.String value) :: rest ->
                      collect ((name, value) :: acc) rest
                  | _ -> None
                in
                collect [] entries
            | Some _ -> None
          in
          match (string_field "key", metadata) with
          | Some key, Some metadata -> Some (Legacy_key { key; metadata })
          | _ -> None)
      | Some "wellknown" -> (
          match (string_field "key", string_field "token") with
          | Some key, Some token -> Some (Legacy_wellknown { key; token })
          | _ -> None)
      | _ -> None)
  | _ -> None

let legacy_method_id integration_id =
  if integration_id = "openai" then "chatgpt-browser"
  else if List.mem integration_id [ "github-copilot"; "opencode"; "xai" ]
  then "device"
  else "oauth"

let strip_trailing_slashes s =
  let rec go i = if i > 0 && s.[i - 1] = '/' then go (i - 1) else i in
  String.sub s 0 (go (String.length s))

let import_legacy_credentials ctx filepath =
  match read_file_opt filepath with
  | None -> Ok ()
  | Some content -> (
      match Json.parse content with
      | Ok (Json.Object entries) ->
          let origins = ref [] in
          let* () =
            List.fold_left
              (fun acc (id, raw) ->
                let* () = acc in
                match legacy_value_of_json raw with
                | None -> Ok ()
                | Some value ->
                    let integration_id = strip_trailing_slashes id in
                    if integration_id = "" then Ok ()
                    else begin
                      (match value with
                       | Legacy_wellknown _ ->
                           origins := integration_id :: !origins
                       | _ -> ());
                      let* existing =
                        exists_row ctx [ "id" ]
                          ("FROM credential WHERE integration_id = "
                          ^ Sqlite_store.sql_text integration_id)
                      in
                      if existing then Ok ()
                      else
                        let credential : Credential.value =
                          match value with
                          | Legacy_key { key; metadata } ->
                              Credential.Key
                                {
                                  key;
                                  metadata =
                                    Option.map
                                      (List.map (fun (name, value) ->
                                           (name, Json.String value)))
                                      metadata;
                                }
                          | Legacy_wellknown { token; _ } ->
                              Credential.Key { key = token; metadata = None }
                          | Legacy_oauth
                              {
                                refresh;
                                access;
                                expires;
                                account_id;
                                enterprise_url;
                              } ->
                              let metadata =
                                match (account_id, enterprise_url) with
                                | None, None -> None
                                | _ ->
                                    Some
                                      ((match account_id with
                                        | Some id ->
                                            [ ("accountID", Json.String id) ]
                                        | None -> [])
                                      @
                                      match enterprise_url with
                                      | Some url ->
                                          [ ("enterpriseUrl", Json.String url) ]
                                      | None -> [])
                              in
                              Credential.OAuth
                                {
                                  method_id =
                                    legacy_method_id integration_id;
                                  refresh;
                                  access;
                                  expires;
                                  metadata;
                                }
                        in
                        let label =
                          match credential with
                          | Credential.OAuth _ -> "OAuth"
                          | _ -> "API key"
                        in
                        let now = Message.now_ms () in
                        exec ctx
                          ("INSERT INTO credential (id, integration_id, \
                            label, value, time_created, time_updated) \
                            VALUES ("
                          ^ String.concat ", "
                              [
                                Sqlite_store.sql_text
                                  (Credential.create_id ());
                                Sqlite_store.sql_text integration_id;
                                Sqlite_store.sql_text label;
                                Sqlite_store.sql_text
                                  (Credential.value_to_string credential);
                                Int64.to_string now;
                                Int64.to_string now;
                              ]
                          ^ ");")
                    end)
              (Ok ()) entries
          in
          let origins = List.rev !origins in
          if origins = [] then Ok ()
          else
            let* stored =
              query_one ctx [ "value" ]
                ("FROM kv WHERE key = "
                ^ Sqlite_store.sql_text wellknown_sources_key)
            in
            let current =
              match stored with
              | Some [ Some value ] -> (
                  match Json.parse value with
                  | Ok (Json.Array items) ->
                      List.filter_map
                        (function Json.String s -> Some s | _ -> None)
                        items
                  | _ -> [])
              | _ -> []
            in
            let merged =
              List.fold_left
                (fun acc item ->
                  if List.mem item acc then acc else acc @ [ item ])
                [] (current @ origins)
            in
            let now = Message.now_ms () in
            exec ctx
              ("INSERT INTO kv (key, value, time_created, time_updated) \
                VALUES ("
              ^ String.concat ", "
                  [
                    Sqlite_store.sql_text wellknown_sources_key;
                    Sqlite_store.sql_text
                      (Json.to_string
                         (Json.Array
                            (List.map (fun s -> Json.String s) merged)));
                    Int64.to_string now;
                    Int64.to_string now;
                  ]
              ^ ") ON CONFLICT (key) DO UPDATE SET value = \
                 excluded.value, time_updated = excluded.time_updated;")
      | _ ->
          (* Not a JSON object: the original logs a warning and skips. *)
          Ok ())

let import_legacy_credentials_migration ctx =
  import_legacy_credentials ctx (Filename.concat ctx.data_dir "auth.json")

(* --- media type sniffing (packages/ai/src/utils/media-type.ts) -------------- *)

let detect_media_type bytes =
  let len = String.length bytes in
  let byte i = Char.code bytes.[i] in
  let starts_with prefix =
    len >= List.length prefix
    && List.for_all2 (fun i value -> byte i = value)
         (List.init (List.length prefix) Fun.id)
         prefix
  in
  let ascii start stop =
    if len < stop then "" else String.sub bytes start (stop - start)
  in
  if starts_with [ 0x89; 0x50; 0x4e; 0x47; 0x0d; 0x0a; 0x1a; 0x0a ] then
    Some "image/png"
  else if starts_with [ 0xff; 0xd8; 0xff ] then Some "image/jpeg"
  else if starts_with [ 0x47; 0x49; 0x46; 0x38 ] then Some "image/gif"
  else if len >= 12 && ascii 0 4 = "RIFF" then
    match ascii 8 12 with
    | "WEBP" -> Some "image/webp"
    | "WAVE" -> Some "audio/wav"
    | "AVI " -> Some "video/x-msvideo"
    | _ -> None
  else if
    len >= 12 && ascii 0 4 = "FORM"
    && List.mem (ascii 8 12) [ "AIFF"; "AIFC" ]
  then Some "audio/aiff"
  else if starts_with [ 0x25; 0x50; 0x44; 0x46 ] then
    Some "application/pdf"
  else if len >= 12 && ascii 4 8 = "ftyp" then
    let brand = ascii 8 12 in
    let box_size =
      (byte 0 lsl 24) lor (byte 1 lsl 16) lor (byte 2 lsl 8) lor byte 3
    in
    let box_end = min box_size len in
    let compatible =
      List.init
        (max 0 ((box_end - 16) / 4))
        (fun index -> ascii (16 + (index * 4)) (20 + (index * 4)))
    in
    let generic = brand = "mif1" || brand = "msf1" in
    if
      brand = "avif" || brand = "avis"
      || (generic && (List.mem "avif" compatible || List.mem "avis" compatible))
    then Some "image/avif"
    else if generic || List.mem brand [ "heic"; "heix"; "hevc"; "hevx" ] then
      Some "image/heic"
    else if brand = "qt  " then Some "video/quicktime"
    else if brand = "M4A " then Some "audio/mp4"
    else Some "video/mp4"
  else if starts_with [ 0x1a; 0x45; 0xdf; 0xa3 ] then
    (* DocType element (ID 0x4282) names WebM or Matroska. *)
    let window = ascii 4 (min 64 len) in
    let marker = "\x42\x82\x88matroska" in
    let rec contains i =
      i + String.length marker <= String.length window
      && (String.sub window i (String.length marker) = marker
         || contains (i + 1))
    in
    Some (if contains 0 then "video/x-matroska" else "video/webm")
  else if starts_with [ 0x49; 0x44; 0x33 ] && len >= 4 && byte 3 >= 2 && byte 3 <= 4
  then Some "audio/mpeg"
  else if len >= 3 && byte 0 = 0xff then
    if byte 1 land 0xf6 = 0xf0 then Some "audio/aac"
    else
      let layer = (byte 1 lsr 1) land 0x03 in
      if
        byte 1 land 0xe0 = 0xe0
        && (byte 1 lsr 3) land 0x03 <> 1
        && (layer = 1 || layer = 2)
        && byte 2 lsr 4 <> 0x0f
        && (byte 2 lsr 2) land 0x03 <> 0x03
      then Some "audio/mpeg"
      else None
  else if starts_with [ 0x4f; 0x67; 0x67; 0x53; 0x00 ] then
    Some (if ascii 28 35 = "\x80theora" then "video/ogg" else "audio/ogg")
  else if starts_with [ 0x66; 0x4c; 0x61; 0x43 ] then Some "audio/flac"
  else None

(* BlobStore.ID: ^blob_[0-9a-f]{12}[0-9A-Za-z]{14}$ *)
let is_blob_id name =
  let len = String.length name in
  len = 31
  && String.sub name 0 5 = "blob_"
  &&
  let hex i =
    let c = name.[i] in
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
  in
  let alnum i =
    let c = name.[i] in
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  in
  List.for_all hex (List.init 12 (fun i -> 5 + i))
  && List.for_all alnum (List.init 14 (fun i -> 17 + i))

(* --- 20261130201611_blob_catalog --------------------------------------------- *)

let blob_catalog ctx =
  let* () =
    run_statements ctx
      [
        {|
        CREATE TABLE `blob_v2` (
          `id` text PRIMARY KEY,
          `session_id` text,
          `mime` text NOT NULL,
          `bytes` integer NOT NULL,
          `name` text,
          `width` integer,
          `height` integer,
          `duration_ms` integer,
          `metadata` text,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL
        );
      |};
        "CREATE INDEX `blob_v2_session_idx` ON `blob_v2` \
         (`session_id`,`time_created`) WHERE \"blob_v2\".\"session_id\" \
         is not null;";
      ]
  in
  (* The store before blob_v2 kept each blob as a file named by its
     ID, with no row. Gives each one a row; a file that can't be
     read is left as it is rather than holding up the upgrade. *)
  let directory = Filename.concat ctx.data_dir "blobs" in
  let names =
    try Array.to_list (Sys.readdir directory) with Sys_error _ -> []
  in
  List.fold_left
    (fun acc id ->
      let* () = acc in
      if not (is_blob_id id) then Ok ()
      else
        let path = Filename.concat directory id in
        match
          (try
             let stat = Unix.stat path in
             let ic = open_in_bin path in
             let head =
               Fun.protect
                 ~finally:(fun () -> close_in_noerr ic)
                 (fun () ->
                   let buf = Bytes.create 64 in
                   let n = input ic buf 0 64 in
                   Bytes.sub_string buf 0 n)
             in
             Some (stat, head)
           with Unix.Unix_error _ | Sys_error _ -> None)
        with
        | None -> Ok ()
        | Some (stat, head) ->
            let mime =
              Option.value (detect_media_type head)
                ~default:"application/octet-stream"
            in
            let time =
              Int64.of_float (Float.round (stat.Unix.st_mtime *. 1000.))
            in
            exec ctx
              ("INSERT OR IGNORE INTO blob_v2 (id, mime, bytes, \
                time_created, time_updated) VALUES ("
              ^ String.concat ", "
                  [
                    Sqlite_store.sql_text id;
                    Sqlite_store.sql_text mime;
                    string_of_int stat.Unix.st_size;
                    Int64.to_string time;
                    Int64.to_string time;
                  ]
              ^ ");"))
    (Ok ()) names

(* --- 20261202041631_blob_hash ------------------------------------------------- *)

let transient_errors = [ Unix.EBUSY; Unix.EAGAIN; Unix.EMFILE; Unix.ENFILE ]

let hash_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let buf = Buffer.create 65536 in
      let chunk = Bytes.create 65536 in
      let rec loop () =
        let n = input ic chunk 0 (Bytes.length chunk) in
        if n > 0 then begin
          Buffer.add_subbytes buf chunk 0 n;
          loop ()
        end
      in
      loop ();
      Provider_bedrock.sha256_hex (Buffer.contents buf))

let copy_file from_path to_path =
  let ic = open_in_bin from_path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let oc = open_out_bin to_path in
      Fun.protect
        ~finally:(fun () -> close_out_noerr oc)
        (fun () ->
          let chunk = Bytes.create 65536 in
          let rec loop () =
            let n = input ic chunk 0 (Bytes.length chunk) in
            if n > 0 then begin
              output oc chunk 0 n;
              loop ()
            end
          in
          loop ()))

(* A file system without hard links gets a copy instead, renamed
   into place so the hash file only appears whole. *)
let link_once from_path to_path =
  try Unix.link from_path to_path
  with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  | Unix.Unix_error _ ->
      let part = to_path ^ "." ^ Filename.basename from_path ^ ".part" in
      copy_file from_path part;
      Unix.rename part to_path

let blob_hash ctx =
  let directory = Filename.concat ctx.data_dir "blobs" in
  let* () =
    exec ctx
      {|
        CREATE TABLE `__new_blob_v2` (
          `id` text PRIMARY KEY,
          `session_id` text,
          `hash` text NOT NULL,
          `mime` text NOT NULL,
          `bytes` integer NOT NULL,
          `name` text,
          `width` integer,
          `height` integer,
          `duration_ms` integer,
          `metadata` text,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL
        );
      |}
  in
  let* rows = query ctx [ "id" ] "FROM blob_v2" in
  let ids = List.filter_map (function [ Some id ] -> Some id | _ -> None) rows in
  (* A lock or a full file table clears up on its own, so those fail
     the migration, which rolls back and runs again next start.
     Retrying can't fix any other error, so that row isn't carried
     over rather than keeping the server from starting. *)
  let* hashed =
    List.fold_left
      (fun acc id ->
        let* hashed = acc in
        match
          (try Ok (hash_file (Filename.concat directory id))
           with
           | Unix.Unix_error (error, _, _) -> Error error
           | Sys_error _ -> Error Unix.ENOENT)
        with
        | Ok hash -> Ok (hashed @ [ (id, hash) ])
        | Error error when List.mem error transient_errors ->
            Error
              (Sqlite_store.Sqlite_error
                 ("blob hash: " ^ Unix.error_message error))
        | Error _ -> Ok hashed)
      (Ok []) ids
  in
  let* () =
    List.fold_left
      (fun acc (id, hash) ->
        let* () = acc in
        exec ctx
          ("INSERT INTO __new_blob_v2 (id, session_id, hash, mime, \
            bytes, name, width, height, duration_ms, metadata, \
            time_created, time_updated) SELECT id, session_id, "
          ^ Sqlite_store.sql_text hash
          ^ ", mime, bytes, name, width, height, duration_ms, \
             metadata, time_created, time_updated FROM blob_v2 WHERE \
             id = "
          ^ Sqlite_store.sql_text id ^ ";"))
      (Ok ()) hashed
  in
  let* () =
    run_statements ctx
      [
        "DROP TABLE `blob_v2`;";
        "ALTER TABLE `__new_blob_v2` RENAME TO `blob_v2`;";
        "CREATE INDEX `blob_v2_hash_idx` ON `blob_v2` (`hash`);";
        "CREATE INDEX `blob_v2_session_idx` ON `blob_v2` \
         (`session_id`,`time_created`) WHERE \"blob_v2\".\"session_id\" \
         is not null;";
      ]
  in
  (* Linked, not moved, so a rerun after a failed commit still finds
     every old file; the next migration removes them. *)
  List.iter
    (fun (id, hash) ->
      link_once
        (Filename.concat directory id)
        (Filename.concat directory hash))
    hashed;
  Ok ()

(* --- 20261202051500_blob_hash_cleanup ----------------------------------------- *)

(* Removes the files blob_hash linked to their hash, once that has
   committed. Safe to rerun. *)
let blob_hash_cleanup ctx =
  let directory = Filename.concat ctx.data_dir "blobs" in
  let* rows = query ctx [ "id" ] "FROM blob_v2" in
  let ids = List.filter_map (function [ Some id ] -> Some id | _ -> None) rows in
  let rec go = function
    | [] -> Ok ()
    | id :: rest -> (
        match
          (try
             Unix.unlink (Filename.concat directory id);
             Ok ()
           with
           | Unix.Unix_error (Unix.ENOENT, _, _) -> Ok ()
           | Unix.Unix_error (error, _, _) ->
               Error
                 (Sqlite_store.Sqlite_error (Unix.error_message error)))
        with
        | Ok () -> go rest
        | Error error -> Error error)
  in
  go ids

(* --- 20261211112203_session_asset ---------------------------------------------- *)

(* Defined after the registry data below, which carries its
   statements; the registry entry forwards through this reference. *)
let session_asset_impl = ref (fun _ -> Ok ())
let session_asset_forward ctx = !session_asset_impl ctx
let session_asset_statements =
  [
    {sql|
        CREATE TABLE `session_asset` (
          `id` text PRIMARY KEY,
          `session_id` text NOT NULL,
          `message_id` text NOT NULL,
          `seq` integer NOT NULL,
          `position` integer NOT NULL,
          `call_id` text,
          `source` text NOT NULL,
          `type` text NOT NULL,
          `mime` text NOT NULL,
          `name` text,
          `key` text NOT NULL,
          `blob_id` text,
          `path` text,
          `environment_id` text,
          `bytes` integer,
          `width` integer,
          `height` integer,
          `duration_ms` integer,
          `text` text,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `fk_session_asset_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE,
          CONSTRAINT `fk_session_asset_blob_id_blob_v2_id_fk` FOREIGN KEY (`blob_id`) REFERENCES `blob_v2`(`id`) ON DELETE SET NULL
        );
      |sql};
    {sql|CREATE INDEX `session_asset_session_seq_idx` ON `session_asset` (`session_id`,`seq`,`position`);|sql};
    {sql|CREATE INDEX `session_asset_session_key_idx` ON `session_asset` (`session_id`,`key`);|sql};
    {sql|CREATE INDEX `session_asset_blob_idx` ON `session_asset` (`blob_id`);|sql};
  ]

let all =
  [
    { id = "20260127222353_familiar_lady_ursula"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `project` (
          `id` text PRIMARY KEY,
          `worktree` text NOT NULL,
          `vcs` text,
          `name` text,
          `icon_url` text,
          `icon_color` text,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          `time_initialized` integer,
          `sandboxes` text NOT NULL
        );
      |sql};
            {sql|
        CREATE TABLE `message` (
          `id` text PRIMARY KEY,
          `session_id` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          `data` text NOT NULL,
          CONSTRAINT `fk_message_session_id_session_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|
        CREATE TABLE `part` (
          `id` text PRIMARY KEY,
          `message_id` text NOT NULL,
          `session_id` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          `data` text NOT NULL,
          CONSTRAINT `fk_part_message_id_message_id_fk` FOREIGN KEY (`message_id`) REFERENCES `message`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|
        CREATE TABLE `permission` (
          `project_id` text PRIMARY KEY,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          `data` text NOT NULL,
          CONSTRAINT `fk_permission_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|
        CREATE TABLE `session` (
          `id` text PRIMARY KEY,
          `project_id` text NOT NULL,
          `parent_id` text,
          `slug` text NOT NULL,
          `directory` text NOT NULL,
          `title` text NOT NULL,
          `version` text NOT NULL,
          `share_url` text,
          `summary_additions` integer,
          `summary_deletions` integer,
          `summary_files` integer,
          `summary_diffs` text,
          `revert` text,
          `permission` text,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          `time_compacting` integer,
          `time_archived` integer,
          CONSTRAINT `fk_session_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|
        CREATE TABLE `todo` (
          `session_id` text NOT NULL,
          `content` text NOT NULL,
          `status` text NOT NULL,
          `priority` text NOT NULL,
          `position` integer NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `todo_pk` PRIMARY KEY(`session_id`, `position`),
          CONSTRAINT `fk_todo_session_id_session_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|
        CREATE TABLE `session_share` (
          `session_id` text PRIMARY KEY,
          `id` text NOT NULL,
          `secret` text NOT NULL,
          `url` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `fk_session_share_session_id_session_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE INDEX `message_session_idx` ON `message` (`session_id`);|sql};
            {sql|CREATE INDEX `part_message_idx` ON `part` (`message_id`);|sql};
            {sql|CREATE INDEX `part_session_idx` ON `part` (`session_id`);|sql};
            {sql|CREATE INDEX `session_project_idx` ON `session` (`project_id`);|sql};
            {sql|CREATE INDEX `session_parent_idx` ON `session` (`parent_id`);|sql};
            {sql|CREATE INDEX `todo_session_idx` ON `todo` (`session_id`);|sql};
          ] };
    { id = "20260211171708_add_project_commands"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `project` ADD `commands` text;|sql};
          ] };
    { id = "20260213144116_wakeful_the_professor"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `control_account` (
          `email` text NOT NULL,
          `url` text NOT NULL,
          `access_token` text NOT NULL,
          `refresh_token` text NOT NULL,
          `token_expiry` integer,
          `active` integer NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `control_account_pk` PRIMARY KEY(`email`, `url`)
        );
      |sql};
          ] };
    { id = "20260225215848_workspace"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `workspace` (
          `id` text PRIMARY KEY,
          `branch` text,
          `project_id` text NOT NULL,
          `config` text NOT NULL,
          CONSTRAINT `fk_workspace_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |sql};
          ] };
    { id = "20260227213759_add_session_workspace_id"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session` ADD `workspace_id` text;|sql};
            {sql|CREATE INDEX `session_workspace_idx` ON `session` (`workspace_id`);|sql};
          ] };
    { id = "20260228203230_blue_harpoon"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `account` (
          `id` text PRIMARY KEY,
          `email` text NOT NULL,
          `url` text NOT NULL,
          `access_token` text NOT NULL,
          `refresh_token` text NOT NULL,
          `token_expiry` integer,
          `selected_org_id` text,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL
        );
      |sql};
            {sql|
        CREATE TABLE `account_state` (
          `id` integer PRIMARY KEY NOT NULL,
          `active_account_id` text,
          FOREIGN KEY (`active_account_id`) REFERENCES `account`(`id`) ON UPDATE no action ON DELETE set null
        );
      |sql};
          ] };
    { id = "20260303231226_add_workspace_fields"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `workspace` ADD `type` text NOT NULL;|sql};
            {sql|ALTER TABLE `workspace` ADD `name` text;|sql};
            {sql|ALTER TABLE `workspace` ADD `directory` text;|sql};
            {sql|ALTER TABLE `workspace` ADD `extra` text;|sql};
            {sql|ALTER TABLE `workspace` DROP COLUMN `config`;|sql};
          ] };
    { id = "20260309230000_move_org_to_state"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `account_state` ADD `active_org_id` text;|sql};
            {sql|UPDATE `account_state` SET `active_org_id` = (SELECT `selected_org_id` FROM `account` WHERE `account`.`id` = `account_state`.`active_account_id`);|sql};
            {sql|ALTER TABLE `account` DROP COLUMN `selected_org_id`;|sql};
          ] };
    { id = "20260312043431_session_message_cursor"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP INDEX IF EXISTS `message_session_idx`;|sql};
            {sql|DROP INDEX IF EXISTS `part_message_idx`;|sql};
            {sql|CREATE INDEX `message_session_time_created_id_idx` ON `message` (`session_id`,`time_created`,`id`);|sql};
            {sql|CREATE INDEX `part_message_id_id_idx` ON `part` (`message_id`,`id`);|sql};
          ] };
    { id = "20260323234822_events"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `event_sequence` (
          `aggregate_id` text PRIMARY KEY,
          `seq` integer NOT NULL
        );
      |sql};
            {sql|
        CREATE TABLE `event` (
          `id` text PRIMARY KEY,
          `aggregate_id` text NOT NULL,
          `seq` integer NOT NULL,
          `type` text NOT NULL,
          `data` text NOT NULL,
          CONSTRAINT `fk_event_aggregate_id_event_sequence_aggregate_id_fk` FOREIGN KEY (`aggregate_id`) REFERENCES `event_sequence`(`aggregate_id`) ON DELETE CASCADE
        );
      |sql};
          ] };
    { id = "20260410174513_workspace-name"; foreign_keys = false; body = Imperative workspace_name };
    { id = "20260413175956_chief_energizer"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `session_entry` (
          `id` text PRIMARY KEY,
          `session_id` text NOT NULL,
          `type` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          `data` text NOT NULL,
          CONSTRAINT `fk_session_entry_session_id_session_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE INDEX `session_entry_session_idx` ON `session_entry` (`session_id`);|sql};
            {sql|CREATE INDEX `session_entry_session_type_idx` ON `session_entry` (`session_id`,`type`);|sql};
            {sql|CREATE INDEX `session_entry_time_created_idx` ON `session_entry` (`time_created`);|sql};
          ] };
    { id = "20260423070820_add_icon_url_override"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        ALTER TABLE `project` ADD `icon_url_override` text;
        UPDATE `project` SET `icon_url_override` = `icon_url` WHERE `icon_url` IS NOT NULL;
      |sql};
          ] };
    { id = "20260427172553_slow_nightmare"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `session_message` (
          `id` text PRIMARY KEY,
          `session_id` text NOT NULL,
          `type` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          `data` text NOT NULL,
          CONSTRAINT `fk_session_message_session_id_session_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|DROP INDEX IF EXISTS `session_entry_session_idx`;|sql};
            {sql|DROP INDEX IF EXISTS `session_entry_session_type_idx`;|sql};
            {sql|DROP INDEX IF EXISTS `session_entry_time_created_idx`;|sql};
            {sql|CREATE INDEX `session_message_session_idx` ON `session_message` (`session_id`);|sql};
            {sql|CREATE INDEX `session_message_session_type_idx` ON `session_message` (`session_id`,`type`);|sql};
            {sql|CREATE INDEX `session_message_time_created_idx` ON `session_message` (`time_created`);|sql};
            {sql|DROP TABLE `session_entry`;|sql};
          ] };
    { id = "20260428004200_add_session_path"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session` ADD `path` text;|sql};
          ] };
    { id = "20260501142318_next_venus"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session` ADD `agent` text;|sql};
            {sql|ALTER TABLE `session` ADD `model` text;|sql};
          ] };
    { id = "20260504145000_add_sync_owner"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `event_sequence` ADD `owner_id` text;|sql};
          ] };
    { id = "20260507164347_add_workspace_time"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `workspace` ADD `time_used` integer NOT NULL DEFAULT 0;|sql};
          ] };
    { id = "20260510033149_session_usage"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session` ADD `cost` real DEFAULT 0 NOT NULL;|sql};
            {sql|ALTER TABLE `session` ADD `tokens_input` integer DEFAULT 0 NOT NULL;|sql};
            {sql|ALTER TABLE `session` ADD `tokens_output` integer DEFAULT 0 NOT NULL;|sql};
            {sql|ALTER TABLE `session` ADD `tokens_reasoning` integer DEFAULT 0 NOT NULL;|sql};
            {sql|ALTER TABLE `session` ADD `tokens_cache_read` integer DEFAULT 0 NOT NULL;|sql};
            {sql|ALTER TABLE `session` ADD `tokens_cache_write` integer DEFAULT 0 NOT NULL;|sql};
            {sql|
        UPDATE session
        SET
          cost = coalesce((
            SELECT sum(coalesce(json_extract(message.data, '$.cost'), 0))
            FROM message
            WHERE message.session_id = session.id
              AND json_extract(message.data, '$.role') = 'assistant'
          ), 0),
          tokens_input = coalesce((
            SELECT sum(coalesce(json_extract(message.data, '$.tokens.input'), 0))
            FROM message
            WHERE message.session_id = session.id
              AND json_extract(message.data, '$.role') = 'assistant'
          ), 0),
          tokens_output = coalesce((
            SELECT sum(coalesce(json_extract(message.data, '$.tokens.output'), 0))
            FROM message
            WHERE message.session_id = session.id
              AND json_extract(message.data, '$.role') = 'assistant'
          ), 0),
          tokens_reasoning = coalesce((
            SELECT sum(coalesce(json_extract(message.data, '$.tokens.reasoning'), 0))
            FROM message
            WHERE message.session_id = session.id
              AND json_extract(message.data, '$.role') = 'assistant'
          ), 0),
          tokens_cache_read = coalesce((
            SELECT sum(coalesce(json_extract(message.data, '$.tokens.cache.read'), 0))
            FROM message
            WHERE message.session_id = session.id
              AND json_extract(message.data, '$.role') = 'assistant'
          ), 0),
          tokens_cache_write = coalesce((
            SELECT sum(coalesce(json_extract(message.data, '$.tokens.cache.write'), 0))
            FROM message
            WHERE message.session_id = session.id
              AND json_extract(message.data, '$.role') = 'assistant'
          ), 0)
      |sql};
          ] };
    { id = "20260511000411_data_migration_state"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `data_migration` (
          `name` text PRIMARY KEY,
          `time_completed` integer NOT NULL
        );
      |sql};
          ] };
    { id = "20260511173437_session-metadata"; foreign_keys = true; body = Imperative session_metadata };
    { id = "20260601010001_normalize_storage_paths"; foreign_keys = true;
      body =
        Statements
          [
            {sql|UPDATE project SET worktree = REPLACE(worktree, char(92), '/') WHERE worktree GLOB '[A-Za-z]:' || char(92) || '*' OR worktree LIKE char(92) || char(92) || '%';|sql};
            {sql|UPDATE project SET sandboxes = REPLACE(sandboxes, char(92) || char(92), '/') WHERE instr(sandboxes, char(92)) > 0 AND (worktree GLOB '[A-Za-z]:*' OR worktree LIKE '//%');|sql};
            {sql|UPDATE session SET directory = REPLACE(directory, char(92), '/') WHERE directory GLOB '[A-Za-z]:' || char(92) || '*' OR directory LIKE char(92) || char(92) || '%';|sql};
            {sql|UPDATE session SET path = REPLACE(path, char(92), '/') WHERE path IS NOT NULL AND instr(path, char(92)) > 0 AND (directory GLOB '[A-Za-z]:*' OR directory LIKE '//%');|sql};
          ] };
    { id = "20260601202201_amazing_prowler"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP TABLE `permission`;|sql};
          ] };
    { id = "20260602002951_lowly_union_jack"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `permission` (
          `id` text PRIMARY KEY,
          `project_id` text NOT NULL,
          `action` text NOT NULL,
          `resource` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `fk_permission_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE UNIQUE INDEX `permission_project_action_resource_idx` ON `permission` (`project_id`,`action`,`resource`);|sql};
          ] };
    { id = "20260602182828_add_project_directories"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `project_directory` (
          `project_id` text NOT NULL,
          `directory` text NOT NULL,
          `type` text NOT NULL,
          `time_created` integer NOT NULL,
          CONSTRAINT `project_directory_pk` PRIMARY KEY(`project_id`, `directory`),
          CONSTRAINT `fk_project_directory_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |sql};
          ] };
    { id = "20260603001617_session_message_projection_indexes"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP INDEX IF EXISTS `session_message_session_idx`;|sql};
            {sql|DROP INDEX IF EXISTS `session_message_session_type_idx`;|sql};
            {sql|CREATE INDEX `event_aggregate_seq_idx` ON `event` (`aggregate_id`,`seq`);|sql};
            {sql|CREATE INDEX `session_message_session_time_created_id_idx` ON `session_message` (`session_id`,`time_created`,`id`);|sql};
            {sql|CREATE INDEX `session_message_session_type_time_created_id_idx` ON `session_message` (`session_id`,`type`,`time_created`,`id`);|sql};
          ] };
    { id = "20260603040000_session_message_projection_order"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DELETE FROM `session_message`;|sql};
            {sql|ALTER TABLE `session_message` ADD COLUMN `seq` integer NOT NULL;|sql};
            {sql|DROP INDEX IF EXISTS `session_message_session_type_time_created_id_idx`;|sql};
            {sql|CREATE INDEX `session_message_session_seq_idx` ON `session_message` (`session_id`,`seq`);|sql};
            {sql|CREATE INDEX `session_message_session_type_seq_idx` ON `session_message` (`session_id`,`type`,`seq`);|sql};
          ] };
    { id = "20260603141458_session_input_inbox"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `session_input` (
          `seq` integer PRIMARY KEY AUTOINCREMENT,
          `id` text NOT NULL UNIQUE,
          `session_id` text NOT NULL,
          `prompt` text NOT NULL,
          `delivery` text NOT NULL,
          `promoted_seq` integer,
          `time_created` integer NOT NULL,
          CONSTRAINT `fk_session_input_session_id_session_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE INDEX `session_input_session_pending_seq_idx` ON `session_input` (`session_id`,`promoted_seq`,`seq`);|sql};
          ] };
    { id = "20260603160727_jittery_ezekiel_stane"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP INDEX IF EXISTS `session_input_session_pending_seq_idx`;|sql};
            {sql|CREATE INDEX IF NOT EXISTS `event_aggregate_type_seq_idx` ON `event` (`aggregate_id`,`type`,`seq`);|sql};
            {sql|CREATE INDEX IF NOT EXISTS `session_input_session_pending_delivery_seq_idx` ON `session_input` (`session_id`,`promoted_seq`,`delivery`,`seq`);|sql};
            {sql|CREATE INDEX IF NOT EXISTS `session_message_session_time_created_id_idx` ON `session_message` (`session_id`,`time_created`,`id`);|sql};
          ] };
    { id = "20260604172448_event_sourced_session_input"; foreign_keys = false;
      body =
        Statements
          [
            {sql|DELETE FROM `session_input`;|sql};
            {sql|DELETE FROM `session_message`;|sql};
            {sql|DELETE FROM `event`;|sql};
            {sql|DELETE FROM `event_sequence`;|sql};
            {sql|UPDATE `session` SET `workspace_id` = NULL;|sql};
            {sql|DELETE FROM `workspace`;|sql};
            {sql|DROP INDEX IF EXISTS `event_aggregate_seq_idx`;|sql};
            {sql|CREATE UNIQUE INDEX `event_aggregate_seq_idx` ON `event` (`aggregate_id`,`seq`);|sql};
            {sql|DROP INDEX IF EXISTS `session_message_session_seq_idx`;|sql};
            {sql|CREATE UNIQUE INDEX `session_message_session_seq_idx` ON `session_message` (`session_id`,`seq`);|sql};
            {sql|
        CREATE TABLE `__new_session_input` (
          `id` text PRIMARY KEY,
          `session_id` text NOT NULL,
          `prompt` text NOT NULL,
          `delivery` text NOT NULL,
          `admitted_seq` integer NOT NULL,
          `promoted_seq` integer,
          `time_created` integer NOT NULL,
          CONSTRAINT `fk_session_input_session_id_session_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|DROP TABLE `session_input`;|sql};
            {sql|ALTER TABLE `__new_session_input` RENAME TO `session_input`;|sql};
            {sql|CREATE INDEX `session_input_session_pending_delivery_seq_idx` ON `session_input` (`session_id`,`promoted_seq`,`delivery`,`admitted_seq`);|sql};
            {sql|CREATE UNIQUE INDEX `session_input_session_admitted_seq_idx` ON `session_input` (`session_id`,`admitted_seq`);|sql};
            {sql|CREATE UNIQUE INDEX `session_input_session_promoted_seq_idx` ON `session_input` (`session_id`,`promoted_seq`);|sql};
          ] };
    { id = "20260605003541_add_session_context_snapshot"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `session_context_epoch` (
          `session_id` text PRIMARY KEY,
          `baseline` text NOT NULL,
          `snapshot` text NOT NULL,
          `baseline_seq` integer NOT NULL,
          `replacement_seq` integer,
          `revision` integer DEFAULT 0 NOT NULL,
          CONSTRAINT `fk_session_context_epoch_session_id_session_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session`(`id`) ON DELETE CASCADE
        );
      |sql};
          ] };
    { id = "20260605042240_add_context_epoch_agent"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session_context_epoch` ADD `agent` text DEFAULT 'build' NOT NULL;|sql};
          ] };
    { id = "20260611035744_credential"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `credential` (
          `id` text PRIMARY KEY,
          `connector_id` text NOT NULL,
          `method_id` text NOT NULL,
          `label` text NOT NULL,
          `value` text NOT NULL,
          `active` integer DEFAULT false NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL
        );
      |sql};
            {sql|CREATE UNIQUE INDEX `credential_connector_active_idx` ON `credential` (`connector_id`) WHERE "credential"."active" = 1;|sql};
          ] };
    { id = "20260611192811_lush_chimera"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP INDEX IF EXISTS `credential_connector_active_idx`;|sql};
            {sql|DROP TABLE `credential`;|sql};
            {sql|
        CREATE TABLE `credential` (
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
      |sql};
          ] };
    { id = "20260612174303_project_dir_strategy"; foreign_keys = false;
      body =
        Statements
          [
            {sql|ALTER TABLE `project_directory` ADD `strategy` text;|sql};
            {sql|
        CREATE TABLE `__new_project_directory` (
          `project_id` text NOT NULL,
          `directory` text NOT NULL,
          `type` text,
          `strategy` text,
          `time_created` integer NOT NULL,
          CONSTRAINT `project_directory_pk` PRIMARY KEY(`project_id`, `directory`),
          CONSTRAINT `fk_project_directory_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|INSERT INTO `__new_project_directory`(`project_id`, `directory`, `type`, `time_created`) SELECT `project_id`, `directory`, `type`, `time_created` FROM `project_directory`;|sql};
            {sql|DROP TABLE `project_directory`;|sql};
            {sql|ALTER TABLE `__new_project_directory` RENAME TO `project_directory`;|sql};
          ] };
    { id = "20260622142730_simplify_session_context_epoch"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session_context_epoch` DROP COLUMN `agent`;|sql};
            {sql|ALTER TABLE `session_context_epoch` DROP COLUMN `replacement_seq`;|sql};
            {sql|ALTER TABLE `session_context_epoch` DROP COLUMN `revision`;|sql};
          ] };
    { id = "20260622170816_reset_v2_session_state"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DELETE FROM `session_context_epoch`;|sql};
            {sql|DELETE FROM `session_input`;|sql};
            {sql|DELETE FROM `session_message`;|sql};
            {sql|DELETE FROM `event`;|sql};
            {sql|DELETE FROM `event_sequence`;|sql};
          ] };
    { id = "20260622202450_simplify_session_input"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DELETE FROM `session_context_epoch`;|sql};
            {sql|DELETE FROM `session_input`;|sql};
            {sql|DELETE FROM `session_message`;|sql};
            {sql|DELETE FROM `event`;|sql};
            {sql|DELETE FROM `event_sequence`;|sql};
            {sql|UPDATE `session` SET `workspace_id` = NULL WHERE `workspace_id` IS NOT NULL;|sql};
            {sql|DELETE FROM `workspace`;|sql};
          ] };
    { id = "20260804233008_loose_psylocke"; foreign_keys = true; body = Imperative loose_psylocke };
    { id = "20260805200742_import_legacy_credentials"; foreign_keys = true; body = Imperative import_legacy_credentials_migration };
    { id = "20260808023530_workspace_domain"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP TABLE `workspace`;|sql};
            {sql|
        CREATE TABLE `workspace` (
          `id` text PRIMARY KEY,
          `provider` text NOT NULL,
          `binding` text NOT NULL,
          `created_at` integer NOT NULL,
          `last_used_at` integer NOT NULL
        );
      |sql};
          ] };
    { id = "20260811161259_execution_claim_attempts"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session_v2` ADD `resume_attempts` integer DEFAULT 0 NOT NULL;|sql};
          ] };
    { id = "20260812181746_session_inbox"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `session_inbox` (
          `id` text PRIMARY KEY,
          `session_id` text NOT NULL,
          `type` text NOT NULL,
          `payload` text NOT NULL,
          `delivery` text NOT NULL,
          `enqueued_seq` integer NOT NULL,
          `time_created` integer NOT NULL,
          CONSTRAINT `fk_session_inbox_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE INDEX `session_inbox_session_delivery_seq_idx` ON `session_inbox` (`session_id`,`delivery`,`enqueued_seq`);|sql};
            {sql|CREATE UNIQUE INDEX `session_inbox_session_enqueued_seq_idx` ON `session_inbox` (`session_id`,`enqueued_seq`);|sql};
          ] };
    { id = "20260812213948_worktree"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `worktree` (
          `project_id` text NOT NULL,
          `directory` text NOT NULL,
          `strategy` text,
          `time_created` integer NOT NULL,
          CONSTRAINT `worktree_pk` PRIMARY KEY(`project_id`, `directory`),
          CONSTRAINT `fk_worktree_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|
        INSERT INTO `worktree` (`project_id`, `directory`, `strategy`, `time_created`)
        SELECT
          `project_id`,
          `directory`,
          CASE
            WHEN `strategy` = 'git_worktree' THEN 'git'
            WHEN `strategy` IS NOT NULL THEN `strategy`
            WHEN `type` = 'git_worktree' THEN 'git'
          END,
          `time_created`
        FROM `project_directory`;
      |sql};
          ] };
    { id = "20260819222447_session_viewed_state"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session_v2` ADD `time_idle` integer;|sql};
            {sql|ALTER TABLE `session_v2` ADD `time_viewed` integer;|sql};
            {sql|ALTER TABLE `session_v2` ADD `idle_outcome` text;|sql};
          ] };
    { id = "20260823191254_nullable_workspace_binding"; foreign_keys = false;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `__new_workspace` (
          `id` text PRIMARY KEY,
          `provider` text NOT NULL,
          `binding` text,
          `created_at` integer NOT NULL,
          `last_used_at` integer NOT NULL
        );
      |sql};
            {sql|INSERT INTO `__new_workspace`(`id`, `provider`, `binding`, `created_at`, `last_used_at`) SELECT `id`, `provider`, `binding`, `created_at`, `last_used_at` FROM `workspace`;|sql};
            {sql|DROP TABLE `workspace`;|sql};
            {sql|ALTER TABLE `__new_workspace` RENAME TO `workspace`;|sql};
          ] };
    { id = "20260910120000_clear_v1_session_permission"; foreign_keys = true;
      body =
        Statements
          [
            {sql|UPDATE `session_v2` SET `permission` = NULL;|sql};
          ] };
    { id = "20260923013825_project_time_active"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `project` ADD `time_active` integer DEFAULT 0 NOT NULL;|sql};
            {sql|UPDATE `project` SET `time_active` = `time_updated`;|sql};
          ] };
    { id = "20261007190000_azure_cli_external_credential"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        UPDATE `credential`
        SET `value` = json_remove(json_set(`value`, '$.type', 'external'), '$.access', '$.refresh', '$.expires')
        WHERE `integration_id` = 'azure'
          AND json_extract(`value`, '$.type') = 'oauth'
          AND json_extract(`value`, '$.methodID') = 'azure-cli'
      |sql};
          ] };
    { id = "20261010180456_project_time_archived"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `project` ADD `time_archived` integer;|sql};
          ] };
    { id = "20261024002554_session_allowance"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session_v2` ADD `allowance` real DEFAULT 0 NOT NULL;|sql};
          ] };
    { id = "20261024175301_drop_session_allowance"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session_v2` DROP COLUMN `allowance`;|sql};
          ] };
    { id = "20261025123711_blob"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `blob_ref` (
          `session_id` text NOT NULL,
          `message_id` text NOT NULL,
          `hash` text NOT NULL,
          `seq` integer NOT NULL,
          CONSTRAINT `blob_ref_pk` PRIMARY KEY(`session_id`, `message_id`, `hash`),
          CONSTRAINT `fk_blob_ref_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE,
          CONSTRAINT `fk_blob_ref_hash_blob_hash_fk` FOREIGN KEY (`hash`) REFERENCES `blob`(`hash`) ON DELETE CASCADE
        );
      |sql};
            {sql|
        CREATE TABLE `blob` (
          `hash` text PRIMARY KEY,
          `mime` text NOT NULL,
          `bytes` integer NOT NULL,
          `width` integer,
          `height` integer,
          `data` blob NOT NULL,
          `time_created` integer NOT NULL
        );
      |sql};
            {sql|CREATE INDEX `blob_ref_hash_idx` ON `blob_ref` (`hash`);|sql};
            {sql|CREATE INDEX `blob_ref_session_seq_idx` ON `blob_ref` (`session_id`,`seq`);|sql};
          ] };
    { id = "20261025154125_drop_session_pending"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP INDEX IF EXISTS `session_pending_session_delivery_seq_idx`;|sql};
            {sql|DROP INDEX IF EXISTS `session_pending_session_compaction_idx`;|sql};
            {sql|DROP INDEX IF EXISTS `session_pending_session_admitted_seq_idx`;|sql};
            {sql|DROP TABLE IF EXISTS `session_pending`;|sql};
          ] };
    { id = "20261026223005_schedule"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `schedule` (
          `id` text PRIMARY KEY,
          `session_id` text,
          `name` text,
          `action` text NOT NULL,
          `when` text NOT NULL,
          `tz` text NOT NULL,
          `status` text DEFAULT 'active' NOT NULL,
          `next_due_at` integer,
          `ends_at` integer,
          `remaining_runs` integer,
          `run_count` integer DEFAULT 0 NOT NULL,
          `last_fired_at` integer,
          `last_message_id` text,
          `last_outcome` text,
          `retry_at` integer,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `fk_schedule_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE INDEX `schedule_session_idx` ON `schedule` (`session_id`);|sql};
            {sql|CREATE INDEX `schedule_due_idx` ON `schedule` (`next_due_at`) WHERE "schedule"."status" = 'active' and "schedule"."next_due_at" is not null;|sql};
          ] };
    { id = "20261029002625_session_part"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `session_part` (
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
      |sql};
            {sql|CREATE INDEX `session_part_session_message_idx` ON `session_part` (`session_id`,`message_id`,`ordinal`);|sql};
          ] };
    { id = "20261029073502_session_time_busy"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session_v2` ADD `time_busy` integer;|sql};
          ] };
    { id = "20261029165540_schedule_checks"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `schedule` ADD `check` text;|sql};
            {sql|ALTER TABLE `schedule` ADD `checks` integer DEFAULT 0 NOT NULL;|sql};
            {sql|ALTER TABLE `schedule` ADD `failures` integer DEFAULT 0 NOT NULL;|sql};
            {sql|ALTER TABLE `schedule` ADD `state` text;|sql};
          ] };
    { id = "20261030054400_job"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `job` (
          `notification_id` text PRIMARY KEY,
          `id` text NOT NULL,
          `session_id` text NOT NULL,
          `child_session_id` text,
          `kind` text NOT NULL,
          `title` text,
          `status` text NOT NULL,
          `output` text,
          `error` text,
          `recovery` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL
        );
      |sql};
            {sql|CREATE INDEX `job_session_idx` ON `job` (`session_id`);|sql};
            {sql|CREATE INDEX `job_child_session_idx` ON `job` (`child_session_id`);|sql};
            {sql|CREATE INDEX `job_id_idx` ON `job` (`id`);|sql};
            {sql|
        INSERT OR IGNORE INTO `job` (
          `notification_id`, `id`, `session_id`, `child_session_id`, `kind`, `title`,
          `status`, `output`, `error`, `recovery`, `time_created`, `time_updated`
        )
        SELECT
          json_extract(`value`, '$.notificationID'),
          json_extract(`value`, '$.id'),
          COALESCE(json_extract(`value`, '$.recovery.sessionID'), json_extract(`value`, '$.recovery.parentSessionID')),
          json_extract(`value`, '$.recovery.childSessionID'),
          json_extract(`value`, '$.recovery.kind'),
          COALESCE(
            json_extract(`value`, '$.recovery.command'),
            json_extract(`value`, '$.recovery.description'),
            json_extract(`value`, '$.recovery.path')
          ),
          json_extract(`value`, '$.status'),
          json_extract(`value`, '$.output'),
          json_extract(`value`, '$.error'),
          json_extract(`value`, '$.recovery'),
          `time_created`,
          `time_updated`
        FROM `kv`
        WHERE `key` LIKE 'job.background/%'
          AND json_extract(`value`, '$.notificationID') IS NOT NULL
          AND json_extract(`value`, '$.id') IS NOT NULL
          AND COALESCE(json_extract(`value`, '$.recovery.sessionID'), json_extract(`value`, '$.recovery.parentSessionID')) IS NOT NULL;
      |sql};
            {sql|DELETE FROM `kv` WHERE `key` LIKE 'job.background/%';|sql};
          ] };
    { id = "20261116043204_automation"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `automation` (
          `id` text PRIMARY KEY,
          `project_id` text NOT NULL,
          `session_id` text,
          `directory` text NOT NULL,
          `name` text NOT NULL,
          `trigger` text NOT NULL,
          `tz` text NOT NULL,
          `action` text NOT NULL,
          `status` text DEFAULT 'active' NOT NULL,
          `next_due_at` integer,
          `expires_at` integer,
          `run_count` integer DEFAULT 0 NOT NULL,
          `failures` integer DEFAULT 0 NOT NULL,
          `last_run_at` integer,
          `last_message_id` text,
          `last_outcome` text,
          `last_output` text,
          `retry_at` integer,
          `state` text,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL
        );
      |sql};
            {sql|DROP INDEX IF EXISTS `schedule_session_idx`;|sql};
            {sql|DROP INDEX IF EXISTS `schedule_due_idx`;|sql};
            {sql|CREATE INDEX `automation_project_idx` ON `automation` (`project_id`);|sql};
            {sql|CREATE INDEX `automation_session_idx` ON `automation` (`session_id`);|sql};
            {sql|CREATE INDEX `automation_due_idx` ON `automation` (`next_due_at`) WHERE "automation"."status" = 'active' and "automation"."next_due_at" is not null;|sql};
            {sql|
        INSERT INTO `automation` (
          `id`, `project_id`, `session_id`, `directory`, `name`, `trigger`, `tz`, `action`, `status`,
          `next_due_at`, `expires_at`, `run_count`, `last_run_at`, `last_message_id`, `last_outcome`,
          `retry_at`, `time_created`, `time_updated`
        )
        SELECT
          'aut_' || substr(s.`id`, 5),
          v.`project_id`,
          s.`session_id`,
          v.`directory`,
          coalesce(s.`name`, substr(json_extract(s.`action`, '$.prompt'), 1, 60)),
          CASE json_extract(s.`when`, '$.type')
            WHEN 'in' THEN json_object('type', 'at', 'at', strftime('%Y-%m-%dT%H:%M:%fZ', s.`next_due_at` / 1000.0, 'unixepoch'))
            ELSE s.`when`
          END,
          s.`tz`,
          json_object('type', 'prompt', 'prompt', json_extract(s.`action`, '$.prompt'), 'to', json_object('session', s.`session_id`)),
          s.`status`,
          s.`next_due_at`,
          s.`ends_at`,
          s.`run_count`,
          s.`last_fired_at`,
          s.`last_message_id`,
          s.`last_outcome`,
          s.`retry_at`,
          s.`time_created`,
          s.`time_updated`
        FROM `schedule` s
        JOIN `session_v2` v ON v.`id` = s.`session_id`
        WHERE s.`status` IN ('active', 'paused')
          AND s.`check` IS NULL
          AND s.`remaining_runs` IS NULL
          AND s.`next_due_at` IS NOT NULL;
      |sql};
            {sql|DROP TABLE `schedule`;|sql};
          ] };
    { id = "20261116181958_automation_event_position"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `automation` ADD `event_position` text;|sql};
          ] };
    { id = "20261116213417_automation_active_index"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP INDEX IF EXISTS `automation_due_idx`;|sql};
            {sql|CREATE INDEX `automation_active_idx` ON `automation` (`next_due_at`) WHERE "automation"."status" = 'active';|sql};
          ] };
    { id = "20261119211416_machine"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `machine` (
          `id` text PRIMARY KEY,
          `time_created` integer NOT NULL
        );
      |sql};
          ] };
    { id = "20261120004954_machine-key"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `machine` ADD `key` text;|sql};
            {sql|CREATE UNIQUE INDEX `machine_key_idx` ON `machine` (`key`);|sql};
          ] };
    { id = "20261123115523_space"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `space` (
          `space` text NOT NULL,
          `key` text NOT NULL,
          `value` text,
          `revision` integer NOT NULL,
          CONSTRAINT `space_pk` PRIMARY KEY(`space`, `key`)
        );
      |sql};
            {sql|CREATE INDEX `space_revision_idx` ON `space` (`space`,`revision`);|sql};
            {sql|CREATE INDEX `space_live_idx` ON `space` (`space`,`revision`) WHERE "space"."value" is not null;|sql};
            {sql|CREATE INDEX `space_tombstone_idx` ON `space` (`space`,`revision`,`value`) WHERE "space"."value" is null;|sql};
          ] };
    { id = "20261125001949_artifact"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `artifact` (
          `id` text PRIMARY KEY,
          `project_id` text NOT NULL,
          `session_id` text,
          `directory` text NOT NULL,
          `provider` text NOT NULL,
          `title` text NOT NULL,
          `entry` text NOT NULL,
          `url` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL
        );
      |sql};
            {sql|CREATE INDEX `artifact_project_idx` ON `artifact` (`project_id`,`time_updated`);|sql};
            {sql|CREATE INDEX `artifact_session_idx` ON `artifact` (`session_id`);|sql};
            {sql|
        INSERT INTO `artifact` (
          `id`, `project_id`, `session_id`, `directory`, `provider`, `title`, `entry`, `url`, `time_created`, `time_updated`
        )
        SELECT
          json_extract(`value`, '$.info.id'),
          json_extract(`value`, '$.projectID'),
          json_extract(`value`, '$.info.sessionID'),
          json_extract(`value`, '$.directory'),
          json_extract(`value`, '$.info.provider'),
          json_extract(`value`, '$.info.title'),
          json_extract(`value`, '$.info.entry'),
          json_extract(`value`, '$.info.url'),
          json_extract(`value`, '$.info.time.created'),
          json_extract(`value`, '$.info.time.updated')
        FROM `kv`
        WHERE `key` >= 'artifact:item:' AND `key` < 'artifact:item;'
      |sql};
            {sql|DELETE FROM `kv` WHERE `key` >= 'artifact:item:' AND `key` < 'artifact:item;'|sql};
          ] };
    { id = "20261125002931_artifact-provider"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `artifact` ADD `visibility` text;|sql};
            {sql|ALTER TABLE `artifact` ADD `destination` text;|sql};
            {sql|ALTER TABLE `artifact` ADD `manifest` text DEFAULT '{"spa":false,"bindings":[],"crons":[]}' NOT NULL;|sql};
            {sql|ALTER TABLE `artifact` ADD `receipt` text;|sql};
            {sql|UPDATE `artifact` SET `visibility` = 'private' WHERE `provider` = 'console';|sql};
            {sql|UPDATE `artifact` SET `visibility` = 'local', `destination` = 'local' WHERE `provider` = 'local';|sql};
          ] };
    { id = "20261130201611_blob_catalog"; foreign_keys = true; body = Imperative blob_catalog };
    { id = "20261201211559_inbox_wake_on_restart"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `session_inbox` ADD `wake_on_restart` integer DEFAULT false NOT NULL;|sql};
          ] };
    { id = "20261202041631_blob_hash"; foreign_keys = true; body = Imperative blob_hash };
    { id = "20261202051500_blob_hash_cleanup"; foreign_keys = true; body = Imperative blob_hash_cleanup };
    { id = "20261203211648_session_parent_time_updated"; foreign_keys = true;
      body =
        Statements
          [
            {sql|DROP INDEX IF EXISTS `session_v2_parent_idx`;|sql};
            {sql|CREATE INDEX `session_v2_parent_time_updated_idx` ON `session_v2` (`parent_id`,`time_updated`);|sql};
          ] };
    { id = "20261206024613_codemode_repl"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `codemode_repl_blob_ref` (
          `session_id` text NOT NULL,
          `hash` text NOT NULL,
          CONSTRAINT `codemode_repl_blob_ref_pk` PRIMARY KEY(`session_id`, `hash`),
          CONSTRAINT `fk_codemode_repl_blob_ref_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|
        CREATE TABLE `codemode_repl_blob` (
          `hash` text PRIMARY KEY,
          `bytes` integer NOT NULL,
          `data` blob NOT NULL
        );
      |sql};
            {sql|
        CREATE TABLE `codemode_repl_session` (
          `session_id` text PRIMARY KEY,
          `mode_key` text NOT NULL,
          `visible_seq` integer NOT NULL,
          `root_blob` blob NOT NULL,
          `bytes` integer NOT NULL,
          `binding_names` text NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `fk_codemode_repl_session_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE INDEX `codemode_repl_blob_ref_hash_idx` ON `codemode_repl_blob_ref` (`hash`);|sql};
          ] };
    { id = "20261206082423_codemode_repl_metadata"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `codemode_repl_session` ADD `metadata` text;|sql};
            {sql|ALTER TABLE `codemode_repl_session` DROP COLUMN `mode_key`;|sql};
            {sql|ALTER TABLE `codemode_repl_session` DROP COLUMN `binding_names`;|sql};
          ] };
    { id = "20261209143635_add_env_secret"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `env_secret` (
          `id` text PRIMARY KEY,
          `name` text NOT NULL,
          `scope` text NOT NULL,
          `scope_key` text NOT NULL,
          `project_id` text,
          `value` text NOT NULL,
          `time_created` integer NOT NULL,
          `time_updated` integer NOT NULL,
          CONSTRAINT `fk_env_secret_project_id_project_id_fk` FOREIGN KEY (`project_id`) REFERENCES `project`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE UNIQUE INDEX `env_secret_scope_key_name_idx` ON `env_secret` (`scope_key`,`name`);|sql};
          ] };
    { id = "20261209191917_session_media_blobs"; foreign_keys = true;
      body =
        Statements
          [
            {sql|
        CREATE TABLE `blob_ref_v2` (
          `session_id` text NOT NULL,
          `message_id` text NOT NULL,
          `blob_id` text NOT NULL,
          `seq` integer NOT NULL,
          CONSTRAINT `blob_ref_v2_pk` PRIMARY KEY(`session_id`, `message_id`, `blob_id`),
          CONSTRAINT `fk_blob_ref_v2_session_id_session_v2_id_fk` FOREIGN KEY (`session_id`) REFERENCES `session_v2`(`id`) ON DELETE CASCADE,
          CONSTRAINT `fk_blob_ref_v2_blob_id_blob_v2_id_fk` FOREIGN KEY (`blob_id`) REFERENCES `blob_v2`(`id`) ON DELETE CASCADE
        );
      |sql};
            {sql|CREATE INDEX `blob_v2_session_hash_idx` ON `blob_v2` (`session_id`,`hash`);|sql};
            {sql|CREATE INDEX `blob_ref_v2_blob_idx` ON `blob_ref_v2` (`blob_id`);|sql};
            {sql|CREATE INDEX `blob_ref_v2_session_seq_idx` ON `blob_ref_v2` (`session_id`,`seq`);|sql};
          ] };
    { id = "20261210063519_automation_timeout"; foreign_keys = true;
      body =
        Statements
          [
            {sql|ALTER TABLE `automation` ADD `timeout` text;|sql};
          ] };
    { id = "20261211112203_session_asset"; foreign_keys = true; body = Imperative session_asset_forward };
  ]

let session_asset ctx =
  (* Two published drafts created the same derived index under
     earlier IDs, one without environment_id. Only discard those
     caches. The first list rebuilds them from messages and blob
     references. *)
  let* draft =
    exists_row ctx [ "id" ]
      "FROM migration WHERE id IN ('20261210185440_session_asset', \
       '20261211110435_session_asset')"
  in
  let* () =
    if draft then
      let* () = exec ctx "DROP TABLE IF EXISTS session_asset;" in
      (* The second draft also dropped timeout, even if its ADD
         migration was already recorded. *)
      let* columns = table_columns ctx "automation" in
      if List.mem "timeout" columns then Ok ()
      else exec ctx "ALTER TABLE automation ADD timeout text;"
    else Ok ()
  in
  run_statements ctx session_asset_statements

let () = session_asset_impl := session_asset

let ids = List.map (fun migration -> migration.id) all

let execute ctx migration =
  match migration.body with
  | Statements statements -> run_statements ctx statements
  | Imperative up -> up ctx

let apply_one ctx migration =
  let run () =
    let* () = exec ctx "BEGIN IMMEDIATE;" in
    let result =
      let* () = execute ctx migration in
      exec ctx
        ("INSERT INTO \"migration\" (id, time_completed) VALUES ("
        ^ Sqlite_store.sql_text migration.id ^ ", "
        ^ Int64.to_string (Message.now_ms ())
        ^ ");")
    in
    match result with
    | Ok () -> exec ctx "COMMIT;"
    | Error error ->
        (* The sqlite3 CLI exits on the first SQL error (.bail on),
           which already rolled the transaction back; a ROLLBACK on
           the respawned connection is then a no-op error. Ignore
           either way and propagate the migration error. *)
        ignore (exec ctx "ROLLBACK;");
        Error error
  in
  if migration.foreign_keys then run ()
  else
    let* () = exec ctx "PRAGMA foreign_keys = OFF;" in
    let result = run () in
    let* () = exec ctx "PRAGMA foreign_keys = ON;" in
    result

(* Seed the journal from a legacy Drizzle journal, once, when the
   journal is empty (migration.ts applyOnly). *)
let seed_from_drizzle ctx =
  let* has_drizzle =
    exists_row ctx [ "name" ]
      "FROM sqlite_master WHERE type = 'table' AND name = \
       '__drizzle_migrations'"
  in
  if not has_drizzle then Ok ()
  else
    let* columns = table_columns ctx "__drizzle_migrations" in
    if List.mem "name" columns then
      exec ctx
        ("INSERT OR IGNORE INTO \"migration\" (id, time_completed) \
          SELECT name, "
        ^ Int64.to_string (Message.now_ms ())
        ^ " FROM \"__drizzle_migrations\" WHERE name IS NOT NULL;")
    else
      let* entries =
        query ctx
          [
            "created_at";
            "strftime('%Y%m%d%H%M%S', created_at / 1000, 'unixepoch')";
          ]
          "FROM \"__drizzle_migrations\" WHERE created_at IS NOT NULL"
      in
      List.fold_left
        (fun acc row ->
          let* () = acc in
          match row with
          | [ Some created_at; Some prefix ] -> (
              match
                List.find_opt
                  (fun migration ->
                    String.length migration.id > String.length prefix
                    && String.sub migration.id 0 (String.length prefix + 1)
                       = prefix ^ "_")
                  all
              with
              | None ->
                  Error
                    (Sqlite_store.Sqlite_error
                       ("Legacy migration timestamp " ^ created_at
                      ^ " does not match any known migration"))
              | Some migration ->
                  exec ctx
                    ("INSERT OR IGNORE INTO \"migration\" (id, \
                      time_completed) VALUES ("
                    ^ Sqlite_store.sql_text migration.id ^ ", "
                    ^ Int64.to_string (Message.now_ms ())
                    ^ ");"))
          | _ -> Ok ())
        (Ok ()) entries

let completed_ids ctx =
  let* rows = query ctx [ "id" ] "FROM \"migration\"" in
  Ok (List.filter_map (function [ Some id ] -> Some id | _ -> None) rows)

(* migration.ts applyOnly. Returns the ids applied by this run, in
   apply order. *)
let apply ?data_dir db =
  let ctx =
    {
      db;
      data_dir =
        Option.value data_dir
          ~default:(Global_paths.current ()).Global_paths.data;
    }
  in
  let* () =
    exec ctx
      "CREATE TABLE IF NOT EXISTS \"migration\" (id TEXT PRIMARY KEY, \
       time_completed INTEGER NOT NULL);"
  in
  let* completed = completed_ids ctx in
  let* completed =
    if completed = [] then
      let* () = seed_from_drizzle ctx in
      completed_ids ctx
    else Ok completed
  in
  List.fold_left
    (fun acc migration ->
      let* applied = acc in
      if List.mem migration.id completed then Ok applied
      else
        let* () = apply_one ctx migration in
        Ok (applied @ [ migration.id ]))
    (Ok []) all
