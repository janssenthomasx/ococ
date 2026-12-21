(* Differential oracle for the sqlite_store crate: drives the
   real lib/sqlite_store.ml + real lib/json.ml over stub
   dependency faces (message/session/session_store/fuzzy/
   message_json/credential/session_blob/session_asset/
   instructions/global_paths/sha256) and a fake sqlite3 CLI
   (fake_sqlite3.py) that logs every script byte-exact and
   answers from a scripted response queue (encoded rows /
   raw lines / EOF error). The SLA harness mirrors the same
   queue, clock, id scripts, virtual FS and stub scripts into
   SqHost; SQL log lines are printed escaped after each step
   so SQL construction is diffed byte for byte. *)

let root = "/tmp/sq_oracle_root"
let fake_bin =
  match Sys.getenv_opt "SQ_FAKE_BIN" with
  | Some path -> path
  | None -> "fake_sqlite3.py"

let log_path =
  match Sys.getenv_opt "SQ_FAKE_LOG" with
  | Some path -> path
  | None -> "/tmp/sq_fake.log"

let queue_path =
  match Sys.getenv_opt "SQ_FAKE_QUEUE" with
  | Some path -> path
  | None -> "/tmp/sq_fake.queue"

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c >= 32 && Char.code c <= 126 ->
          Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c)))
    s;
  Buffer.contents buf

let out name value = Printf.printf "%s [%s]\n" name (esc value)
let out_raw name value = Printf.printf "%s %s\n" name value
let out_int name value = out_raw name (string_of_int value)
let out_i64 name value = out_raw name (Int64.to_string value)
let out_bool name value = out_raw name (if value then "true" else "false")
let section name = Printf.printf "== %s\n" name

let out_opt name = function
  | None -> out name "none"
  | Some value -> out name ("some:" ^ value)

(* --- fake sqlite queue / log --- *)

let read_file path =
  match open_in_bin path with
  | ic ->
      let len = in_channel_length ic in
      let text = really_input_string ic len in
      close_in ic;
      text
  | exception Sys_error _ -> ""

let write_file path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

let queue_push kind lines =
  let oc = open_out_gen [ Open_append; Open_creat; Open_binary ] 0o644 queue_path in
  output_string oc "@@RESP@@\n";
  output_string oc (kind ^ "\n");
  List.iter (fun line -> output_string oc (line ^ "\n")) lines;
  close_out oc

let enc_field = function
  | None -> "N"
  | Some value -> "V" ^ Sqlite_store.hex_encode value

let enc_row fields = String.concat "|" (List.map enc_field fields)
let some value = Some value
let none = None

(* Queue one OK response carrying encoded rows. *)
let q_rows rows = queue_push "OK" (List.map enc_row rows)
let q_ok lines = queue_push "OK" lines
let q_empty () = queue_push "OK" []
let q_err lines = queue_push "ERR" lines

let queue_left () =
  let text = read_file queue_path in
  let rec count i acc =
    if i + 9 > String.length text then acc
    else if String.sub text i 9 = "@@RESP@@\n" then count (i + 9) (acc + 1)
    else count (i + 1) acc
  in
  count 0 0

let replace_all text needle replacement =
  let n = String.length needle and len = String.length text in
  let buf = Buffer.create len in
  let rec go i =
    if i >= len then ()
    else if i + n <= len && String.sub text i n = needle then begin
      Buffer.add_string buf replacement;
      go (i + n)
    end
    else begin
      Buffer.add_char buf text.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

let drain () =
  let text = read_file log_path in
  write_file log_path "";
  let lines = String.split_on_char '\n' text in
  let rec go = function
    | [] -> ()
    | line :: rest when String.length line >= 10 && String.sub line 0 10 = "@@SPAWN@@ " ->
        let argv = String.sub line 10 (String.length line - 10) in
        out "spawn" (replace_all argv fake_bin "fake");
        go rest
    | "@@SCRIPT@@" :: rest ->
        let rec collect acc = function
          | "@@END@@" :: rest -> (List.rev acc, rest)
          | line :: rest -> collect (line :: acc) rest
          | [] -> (List.rev acc, [])
        in
        let script_lines, rest = collect [] rest in
        out "sql" (String.concat "\n" script_lines);
        go rest
    | _ :: rest -> go rest
  in
  go lines;
  List.iter (out "hostlog") (Session_blob.take_log ());
  List.iter (out "hostlog") (Session_asset.take_log ());
  out_int "queue_left" (queue_left ())

(* --- result printers --- *)

let err_text = function
  | Sqlite_store.Sqlite_error message -> "sqlite:" ^ message
  | Sqlite_store.Not_found id -> "notfound:" ^ id
  | Sqlite_store.Decode_error message -> "decode:" ^ message
  | Sqlite_store.Invalid message -> "invalid:" ^ message

let res_unit name = function
  | Ok () -> out name "ok"
  | Error e -> out name ("err:" ^ err_text e)

let res_bool name = function
  | Ok value -> out name ("ok:" ^ if value then "true" else "false")
  | Error e -> out name ("err:" ^ err_text e)

let res_int name = function
  | Ok value -> out name ("ok:" ^ string_of_int value)
  | Error e -> out name ("err:" ^ err_text e)

let res_i64 name = function
  | Ok value -> out name ("ok:" ^ Int64.to_string value)
  | Error e -> out name ("err:" ^ err_text e)

let row_text row =
  "["
  ^ String.concat ","
      (List.map (function None -> "NULL" | Some v -> esc v) row)
  ^ "]"

let res_lines name = function
  | Ok lines -> out name ("ok:" ^ String.concat ";" (List.map esc lines))
  | Error e -> out name ("err:" ^ err_text e)

let res_rows name = function
  | Ok rows -> out name ("ok:" ^ String.concat ";" (List.map row_text rows))
  | Error e -> out name ("err:" ^ err_text e)

let res_row_opt name = function
  | Ok None -> out name "ok:none"
  | Ok (Some row) -> out name ("ok:" ^ row_text row)
  | Error e -> out name ("err:" ^ err_text e)

let bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let model_text = function
  | None -> "none"
  | Some (m : Message.model_ref) ->
      m.id ^ "/" ^ m.providerID ^ "/"
      ^ Option.value m.variant ~default:"<none>"

let message_text message =
  Printf.sprintf "%s|%s|%Ld|uid=%d|refs=%s|%s" (Message.id message)
    (Message.type_name message) (Message.time_created message)
    (Message.base_of message).uid
    (String.concat ","
       (List.map
          (fun (hash, mime, name) ->
            hash ^ ":" ^ mime ^ ":"
            ^ Option.value name ~default:"<none>")
          (Message.base_of message).refs))
    (Message_json.json_to_string (Message_json.to_json message))

let session_text (s : Session.t) =
  Printf.sprintf
    "%s|parent=%s|fork=%s|project=%s|agent=%s|model=%s|cost=%s|tokens=%d,%d,%d,%d,%d|outcome=%s|title=%s|dir=%s|ws=%s|subpath=%s|metadata=%s|permissions=%s|revert=%s|created=%Ld|updated=%Ld|busy=%s|idle=%s|viewed=%s|archived=%s|history=%s"
    s.id
    (Option.value s.parentID ~default:"<none>")
    (match s.fork with
     | None -> "<none>"
     | Some f -> f.sessionID ^ ":" ^ f.boundary_type ^ ":" ^ f.boundary_messageID)
    s.projectID
    (Option.value s.agent ~default:"<none>")
    (model_text s.model) (bits s.cost) s.tokens.input s.tokens.output
    s.tokens.reasoning s.tokens.cache_read s.tokens.cache_write
    (Option.value s.outcome ~default:"<none>")
    (Option.value s.title ~default:"<none>")
    s.location.directory
    (Option.value s.location.workspaceID ~default:"<none>")
    (Option.value s.subpath ~default:"<none>")
    (match s.metadata with
     | None -> "<none>"
     | Some fields -> Json.to_string (Json.Object fields))
    (match s.permissions with
     | None -> "<none>"
     | Some json -> Json.to_string json)
    (match s.revert with
     | None -> "<none>"
     | Some revert -> Json.to_string (Session.revert_json revert))
    s.time_created s.time_updated
    (match s.time_busy with None -> "<none>" | Some v -> Int64.to_string v)
    (match s.time_idle with None -> "<none>" | Some v -> Int64.to_string v)
    (match s.time_viewed with None -> "<none>" | Some v -> Int64.to_string v)
    (match s.time_archived with
     | None -> "<none>"
     | Some v -> Int64.to_string v)
    (String.concat ","
       (List.map
          (fun m -> Message.id m ^ ":" ^ Message.type_name m)
          (Session.history s)))

let res_session name = function
  | Ok session -> out name ("ok:" ^ session_text session)
  | Error e -> out name ("err:" ^ err_text e)

let res_session_opt name = function
  | Ok None -> out name "ok:none"
  | Ok (Some session) -> out name ("ok:" ^ session_text session)
  | Error e -> out name ("err:" ^ err_text e)

let credential_text (e : Credential.entry) =
  Printf.sprintf "%s|%s|%s|active=%b|%s" e.id e.integration_id e.label
    e.active
    (Credential.value_to_string e.value)

let fs_state name path =
  let state =
    match Unix.stat path with
    | stat ->
        Printf.sprintf "%s kind=%s mode=%03o size=%d"
          (if Sys.file_exists path then "exists" else "missing")
          (match stat.Unix.st_kind with
           | Unix.S_REG -> "reg"
           | Unix.S_DIR -> "dir"
           | _ -> "other")
          (stat.Unix.st_perm land 0o777) stat.Unix.st_size
    | exception Unix.Unix_error _ -> "missing"
  in
  out name (path ^ " " ^ state)

(* --- message/session constructors --- *)

let uid_counter = ref 0

let mk_base ?(refs = []) id time_created : Message.base =
  incr uid_counter;
  { id; metadata = None; time_created; uid = !uid_counter; refs }

let user_msg ?files id time_created text =
  Message.User { base = mk_base id time_created; text; files }

let assistant_msg id time_created content =
  Message.Assistant
    {
      base = mk_base id time_created;
      agent = "build";
      model = { id = "m1"; providerID = "prov"; variant = None };
      content;
    }

let other_msg id time_created type_ fields =
  Message.Other { base = mk_base id time_created; type_; fields }

let draft ?(position = 0) ?(source = "tool") ?(type_ = "file")
    ?(mime = "image/png") ?name ?call_id ?hash ?bytes ?candidates ?text slot
    : Session_asset.draft =
  {
    slot;
    position;
    source;
    type_;
    mime;
    name;
    call_id;
    hash;
    bytes;
    candidates;
    text;
  }

let hash_a = String.make 64 'a'
let hash_b = String.make 64 'b'
let hash_c = String.make 64 'c'

let location : Sqlite_store.session_location =
  {
    project_id = "proj1";
    directory = "/work";
    slug = "slug1";
    version = "1.0";
    workspace_id = Some "ws1";
    path = Some "sub";
  }

let session_row ?(id = "ses1") () =
  [
    some id;
    some "proj1";
    some "ws1";
    some "parent1";
    some "fork1";
    some "{\"type\":\"through\",\"messageID\":\"msg9\"}";
    some "slug1";
    some "/work";
    some "sub";
    some "Title";
    some "1.0";
    none;
    some "3";
    none;
    none;
    none;
    some "{\"k\":1}";
    some "1.5";
    some "10";
    some "20";
    some "30";
    some "40";
    some "50";
    some
      "{\"messageID\":\"msg8\",\"partID\":\"p1\",\"snapshot\":\"snap\",\"files\":[{\"path\":\"f.txt\",\"x\":1},{\"other\":2}]}";
    some "[{\"permission\":\"edit\"}]";
    some "build";
    some "{\"id\":\"m1\",\"providerID\":\"prov\"}";
    some "1000";
    some "2000";
    some "2100";
    none;
    some "2200";
    some "done";
    none;
    some "2300";
    none;
    none;
  ]

let () =
  write_file log_path "";
  write_file queue_path "";
  Message.set_now 1700000000000L;
  Sqlite_store.repl_release_hook :=
    (fun id -> Printf.printf "repl_release [%s]\n" (esc id))

let open_ok name result =
  match result with
  | Ok store ->
      out name "ok";
      Some store
  | Error e ->
      out name ("err:" ^ err_text e);
      None

let must = function Some store -> store | None -> failwith "store missing"

let pure () =
  section "pure";
  List.iter
    (fun path -> out ("cli_path " ^ esc path) (Sqlite_store.cli_path path))
    [ ":memory:"; ""; "-db"; "--x"; "rel.db"; "/abs.db"; "-"; "a-b" ];
  out "hex_encode" (Sqlite_store.hex_encode "A\x00\xff~");
  out "hex_decode" (Sqlite_store.hex_decode "4100ff7e");
  out "hex_decode_upper" (Sqlite_store.hex_decode "ABcd");
  (match Sqlite_store.hex_decode "abc" with
   | value -> out "hex_decode_odd" value
   | exception Invalid_argument message -> out "hex_decode_odd" ("exn:" ^ message));
  (match Sqlite_store.hex_decode "zz" with
   | value -> out "hex_decode_bad" value
   | exception Invalid_argument message -> out "hex_decode_bad" ("exn:" ^ message));
  out "sql_text" (Sqlite_store.sql_text "a'b\n");
  out "sql_text_opt_none" (Sqlite_store.sql_text_opt None);
  out "sql_text_opt_some" (Sqlite_store.sql_text_opt (Some "x"));
  out "sql_int64" (Sqlite_store.sql_int64 (-42L));
  out "sql_int" (Sqlite_store.sql_int 7);
  out "sql_bool_t" (Sqlite_store.sql_bool true);
  out "sql_bool_f" (Sqlite_store.sql_bool false);
  out "encoded_column" (Sqlite_store.encoded_column "id");
  out "select_encoded"
    (Sqlite_store.select_encoded [ "id"; "x" ] "FROM t WHERE y = 1");
  out "select_encoded_empty" (Sqlite_store.select_encoded [] "FROM t");
  out "decode_row" (row_text (Sqlite_store.decode_row "N|V6162|V"));
  (match Sqlite_store.decode_row "X1" with
   | row -> out "decode_row_bad" (row_text row)
   | exception Invalid_argument message -> out "decode_row_bad" ("exn:" ^ message));
  List.iter
    (fun line ->
      out_bool ("is_encoded_row " ^ esc line) (Sqlite_store.is_encoded_row line))
    [ ""; "N"; "V61"; "V6"; "Vzz"; "N|V61"; "V61|"; "|V61"; "n"; "VAB" ];
  List.iter
    (fun e -> out "error_to_string" (Sqlite_store.error_to_string e))
    [
      Sqlite_store.Sqlite_error "boom";
      Sqlite_store.Not_found "id1";
      Sqlite_store.Decode_error "bad";
      Sqlite_store.Invalid "no";
    ];
  out "full_tables" (String.concat "," Sqlite_store.full_tables);
  out_int "schema_len" (String.length Sqlite_store.schema_sql);
  out_int "bootstrap_len" (String.length Sqlite_store.bootstrap_sql);
  out "schema_head" (String.sub Sqlite_store.schema_sql 0 60);
  List.iter
    (fun search -> out ("title_pattern " ^ esc search) (Sqlite_store.title_pattern search))
    [
      "";
      "abc";
      "AbC%_";
      "*?[";
      "\xc3\x9f";
      "\xc4\xb0";
      "\xce\xb1\xcf\x82";
      "\xef\xbd\x81";
      "\xff\xfe";
      "a b";
    ];
  List.iter
    (fun path ->
      match Sqlite_store.worktree_absolute path with
      | Ok value -> out ("worktree_absolute " ^ esc path) ("ok:" ^ value)
      | Error e -> out ("worktree_absolute " ^ esc path) ("err:" ^ err_text e))
    [ "/abs"; "C:/win"; "c:/win"; "rel"; ""; "C:win"; "1:/x"; "/"; "ab:/x" ];
  List.iter
    (fun path -> out ("asset_basename " ^ esc path) (Sqlite_store.asset_basename path))
    [ "/a/b/c.png"; "c.png"; "a\\b\\c.png"; "/a/b/"; ""; "\\" ];
  res_i64 "int64_of_text" (Sqlite_store.int64_of_text (Some "-123"));
  res_i64 "int64_of_text_bad" (Sqlite_store.int64_of_text (Some "12x"));
  res_i64 "int64_of_text_none" (Sqlite_store.int64_of_text None);
  res_i64 "int64_of_text_hex" (Sqlite_store.int64_of_text (Some "0x10"));
  res_int "int_of_text" (Sqlite_store.int_of_text (Some "42"));
  out "release_refs_sql" (Sqlite_store.release_refs_sql "session_id = X");
  out "hash_map_of_json_text"
    (match Sqlite_store.hash_map_of_json_text "{\"a\":\"h1\",\"b\":\"h2\"}" with
     | Some pairs ->
         String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)
     | None -> "none");
  out "hash_map_of_json_text_bad"
    (match Sqlite_store.hash_map_of_json_text "{\"a\":1}" with
     | Some _ -> "some"
     | None -> "none");
  out "hash_map_to_json_text"
    (Sqlite_store.hash_map_to_json_text [ ("a", "h1"); ("b", "h2") ]);
  out "instruction_delta_of_json"
    (match
       Sqlite_store.instruction_delta_of_json
         (Json.Object
            [ ("a", Json.String "removed"); ("b", Json.String "h2") ])
     with
     | Some delta ->
         String.concat ","
           (List.map
              (fun (k, v) ->
                k ^ "="
                ^ match v with `Removed -> "removed" | `Hash h -> h)
              delta)
     | None -> "none");
  out "stats_scope" (Sqlite_store.stats_scope [ "s1"; "s2" ] 100 200);
  out "stats_number" (bits (Sqlite_store.stats_number [ some "1.5"; none ] 0));
  out "stats_number_none" (bits (Sqlite_store.stats_number [ some "1.5" ] 5));
  out "stats_number_bad" (bits (Sqlite_store.stats_number [ some "x" ] 0));
  drain ()

let lifecycle () =
  section "lifecycle";
  (* :memory: with schema bootstrap *)
  q_empty ();
  let store =
    must
      (open_ok "open_memory"
         (Sqlite_store.open_store ~sqlite3:fake_bin ":memory:"))
  in
  drain ();
  q_ok [ "raw line"; "" ];
  res_lines "exec_raw" (Sqlite_store.exec store "SELECT 1;");
  drain ();
  q_rows [ [ some "a"; none ]; [ some "b"; some "2" ] ];
  res_rows "query_rows"
    (Sqlite_store.query store [ "id"; "x" ] "FROM t WHERE y = 1");
  drain ();
  q_ok [ "not encoded"; enc_row [ some "z" ]; "Vzz" ];
  res_rows "query_filtered" (Sqlite_store.query store [ "id" ] "FROM t");
  drain ();
  q_rows [ [ some "one" ] ];
  res_row_opt "query_one" (Sqlite_store.query_one store [ "id" ] "FROM t");
  drain ();
  q_empty ();
  res_row_opt "query_one_none" (Sqlite_store.query_one store [ "id" ] "FROM t");
  drain ();
  q_rows [ [ some "1" ] ];
  res_bool "exists_true" (Sqlite_store.exists store "session_v2" "ses1");
  drain ();
  q_empty ();
  res_bool "exists_false" (Sqlite_store.exists store "session_v2" "ses2");
  drain ();
  (* SQL error: EOF with output, connection dies; :memory: cannot reopen *)
  q_err [ "Error: near \"x\": syntax error"; "second line" ];
  res_lines "exec_error" (Sqlite_store.exec store "BAD;");
  drain ();
  res_lines "exec_after_death_memory" (Sqlite_store.exec store "SELECT 1;");
  drain ();
  Sqlite_store.close store;
  out "close_dead" "done";
  drain ();
  (* file store, schema=false, respawn after error (pragma only) *)
  let db_path = root ^ "/nested/dir/app.db" in
  q_empty ();
  let fstore =
    must
      (open_ok "open_file"
         (Sqlite_store.open_store ~sqlite3:fake_bin ~schema:false db_path))
  in
  drain ();
  fs_state "fs_db" db_path;
  fs_state "fs_dir" (root ^ "/nested/dir");
  fs_state "fs_wal" (db_path ^ "-wal");
  q_err [];
  res_lines "exec_error_empty_output" (Sqlite_store.exec fstore "BAD;");
  drain ();
  q_empty ();
  q_rows [ [ some "1" ] ];
  res_bool "exists_after_respawn" (Sqlite_store.exists fstore "t" "id1");
  drain ();
  Sqlite_store.close fstore;
  out "close_file" "done";
  drain ();
  (* reopen existing file with schema: bootstrap again on fresh store *)
  q_empty ();
  let fstore2 =
    must
      (open_ok "open_file_schema"
         (Sqlite_store.open_store ~sqlite3:fake_bin db_path))
  in
  drain ();
  Sqlite_store.close fstore2;
  drain ();
  (* bad executable *)
  let bad =
    open_ok "open_bad_exe"
      (Sqlite_store.open_store ~sqlite3:"/nonexistent/sqlite3-xyz" ":memory:")
  in
  out_bool "open_bad_exe_none" (bad = None);
  drain ();
  (* open_default via Global_paths *)
  Global_paths.set_db (root ^ "/default.db");
  q_empty ();
  let dstore =
    must (open_ok "open_default" (Sqlite_store.open_default ~sqlite3:fake_bin ()))
  in
  drain ();
  fs_state "fs_default" (root ^ "/default.db");
  Sqlite_store.close dstore;
  drain ();
  (* restrict_to_owner with pre-existing wal/shm and loose mode *)
  let loose = root ^ "/loose.db" in
  write_file loose "data";
  Unix.chmod loose 0o644;
  write_file (loose ^ "-wal") "wal";
  Unix.chmod (loose ^ "-wal") 0o644;
  Sqlite_store.restrict_to_owner loose;
  fs_state "fs_loose" loose;
  fs_state "fs_loose_wal" (loose ^ "-wal");
  fs_state "fs_loose_shm" (loose ^ "-shm");
  Sqlite_store.restrict_to_owner ":memory:";
  out "restrict_memory" "done";
  Sqlite_store.mkdir_p (root ^ "/a/b/c");
  Sqlite_store.mkdir_p "";
  Sqlite_store.mkdir_p ".";
  fs_state "fs_mkdir" (root ^ "/a/b/c");
  drain ();
  fstore2

let store_ref : Sqlite_store.t option ref = ref None

let instruction_project store =
  section "instruction_project";
  q_rows
    [
      [ some "core"; some "{\"a\":1}"; some "0" ];
      [ some "gone"; some "{\"b\":2}"; some "1" ];
      [ some "empty"; some ""; some "0" ];
      [ some "bad"; some "{oops"; some "0" ];
      [ none; some "{}"; some "0" ];
      [ some "arr"; some "[1,2]"; some "0" ];
    ];
  (match Sqlite_store.instruction_entries store "ses1" with
   | Ok entries ->
       out "instruction_entries"
         (String.concat ","
            (List.map (fun (k, v) -> k ^ "=" ^ Json.to_string v) entries))
   | Error e -> out "instruction_entries" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  res_unit "instruction_entry_put_some"
    (Sqlite_store.instruction_entry_put store "ses1" "core"
       (Some (Json.Object [ ("a", Json.Number "1") ])));
  drain ();
  q_empty ();
  res_unit "instruction_entry_put_none"
    (Sqlite_store.instruction_entry_put store "ses1" "core" None);
  drain ();
  q_err [ "db locked" ];
  res_unit "instruction_entry_put_err"
    (Sqlite_store.instruction_entry_put store "ses1" "k" None);
  drain ();
  (* respawn pragma after error *)
  q_empty ();
  q_empty ();
  res_unit "upsert_project"
    (Sqlite_store.upsert_project store ~id:"proj1" ~worktree:"/work"
       ~vcs:"git" ~name:"Proj" ());
  drain ();
  q_empty ();
  res_unit "upsert_project_min"
    (Sqlite_store.upsert_project store ~id:"proj2" ~worktree:"/w2" ());
  drain ();
  q_rows [ [ some "proj1"; some "/work"; some "git"; none ] ];
  (match Sqlite_store.get_project store "proj1" with
   | Ok (Some p) ->
       out "get_project"
         (p.project_id ^ "|" ^ p.worktree ^ "|"
         ^ Option.value p.vcs ~default:"<none>"
         ^ "|" ^ Option.value p.name ~default:"<none>")
   | Ok None -> out "get_project" "none"
   | Error e -> out "get_project" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  (match Sqlite_store.get_project store "nope" with
   | Ok None -> out "get_project_none" "none"
   | Ok (Some _) -> out "get_project_none" "some"
   | Error e -> out "get_project_none" ("err:" ^ err_text e));
  drain ();
  q_rows [ [ some "proj1"; none; none; none ] ];
  (match Sqlite_store.get_project store "proj1" with
   | Ok _ -> out "get_project_bad" "ok"
   | Error e -> out "get_project_bad" ("err:" ^ err_text e));
  drain ()

let mk_session () =
  Session.create ~parentID:"parent1"
    ~fork:
      { sessionID = "fork1"; boundary_type = "through"; boundary_messageID = "msg9" }
    ~projectID:"proj1" ~agent:"build"
    ~model:{ id = "m1"; providerID = "prov"; variant = Some "high" }
    ~cost:1.5
    ~tokens:
      { input = 10; output = 20; reasoning = 30; cache_read = 40; cache_write = 50 }
    ~outcome:"done" ~title:"Title"
    ~location:{ directory = "/work"; workspaceID = Some "ws1" }
    ~subpath:"sub"
    ~metadata:[ ("k", Json.Number "1") ]
    ~permissions:(Json.Array [ Json.Object [ ("permission", Json.String "edit") ] ])
    ~revert:
      {
        messageID = "msg8";
        partID = Some "p1";
        snapshot = Some "snap";
        files = Some [ Json.Object [ ("file", Json.String "f.txt") ] ];
      }
    ~time_created:1000L ~time_updated:2000L ~time_busy:2100L ~time_viewed:2200L
    ~time_archived:2300L "ses1"

let session_crud store =
  section "session_crud";
  let session = mk_session () in
  (* insert with location *)
  q_empty ();
  q_empty ();
  res_session "put_session_insert"
    (Sqlite_store.put_session store ~location session);
  drain ();
  (* update with location *)
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_session "put_session_update_loc"
    (Sqlite_store.put_session store ~location session);
  drain ();
  (* update without location, non-global project *)
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_session "put_session_update" (Sqlite_store.put_session store session);
  drain ();
  (* update without location, global project: location sets skipped *)
  let global_session = Session.create ~title:"G" "sesG" in
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_session "put_session_global" (Sqlite_store.put_session store global_session);
  drain ();
  (* insert without location: Invalid *)
  q_empty ();
  res_session "put_session_no_location"
    (Sqlite_store.put_session store (Session.create "sesNew"));
  drain ();
  (* get_session_metadata full row *)
  q_rows [ session_row () ];
  res_session_opt "get_session_metadata"
    (Sqlite_store.get_session_metadata store "ses1");
  drain ();
  q_empty ();
  res_session_opt "get_session_metadata_none"
    (Sqlite_store.get_session_metadata store "nope");
  drain ();
  (* bad rows: model decode, metadata json, time decode, shape *)
  let bad_model = session_row () in
  let bad_model =
    List.mapi (fun i v -> if i = 26 then some "{bad" else v) bad_model
  in
  q_rows [ bad_model ];
  res_session_opt "get_session_bad_model"
    (Sqlite_store.get_session_metadata store "ses1");
  drain ();
  let bad_meta =
    List.mapi (fun i v -> if i = 16 then some "{bad" else v) (session_row ())
  in
  q_rows [ bad_meta ];
  res_session_opt "get_session_bad_metadata"
    (Sqlite_store.get_session_metadata store "ses1");
  drain ();
  let bad_time =
    List.mapi (fun i v -> if i = 27 then some "soon" else v) (session_row ())
  in
  q_rows [ bad_time ];
  res_session_opt "get_session_bad_time"
    (Sqlite_store.get_session_metadata store "ses1");
  drain ();
  q_rows [ [ some "only" ] ];
  res_session_opt "get_session_bad_shape"
    (Sqlite_store.get_session_metadata store "ses1");
  drain ();
  (* minimal row: nulls everywhere optional *)
  let minimal =
    List.mapi
      (fun i _ ->
        match i with
        | 0 -> some "sesMin"
        | 1 -> some "global"
        | 7 -> some "/cwd"
        | 27 -> some "100"
        | 28 -> some "200"
        | _ -> none)
      (session_row ())
  in
  q_rows [ minimal ];
  res_session_opt "get_session_minimal"
    (Sqlite_store.get_session_metadata store "sesMin");
  drain ();
  (* list_sessions variants *)
  q_rows [ session_row (); minimal ];
  (match Sqlite_store.list_sessions store () with
   | Ok sessions ->
       out "list_sessions"
         (String.concat ";" (List.map session_text sessions))
   | Error e -> out "list_sessions" ("err:" ^ err_text e));
  drain ();
  q_rows [ session_row () ];
  (match
     Sqlite_store.list_sessions store ~order:Session_store.Asc
       ~parent:Session_store.Root ~search:"Ti%tle_" ~directory:"/work"
       ~project_id:"proj1" ~archived:true ~limit:5 ()
   with
   | Ok sessions -> out_int "list_sessions_filtered" (List.length sessions)
   | Error e -> out "list_sessions_filtered" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  (match
     Sqlite_store.list_sessions store
       ~parent:(Session_store.Parent "parent1") ~search:"" ~archived:false ()
   with
   | Ok sessions -> out_int "list_sessions_parent" (List.length sessions)
   | Error e -> out "list_sessions_parent" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  (match Sqlite_store.children store "parent1" with
   | Ok sessions -> out_int "children" (List.length sessions)
   | Error e -> out "children" ("err:" ^ err_text e));
  drain ();
  (* create_session: existing *)
  q_rows [ session_row () ];
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_session "create_session_existing"
    (Sqlite_store.create_session store ~id:"ses1" ~location ());
  drain ();
  (* create_session: parent missing *)
  q_empty ();
  q_empty ();
  res_session "create_session_parent_missing"
    (Sqlite_store.create_session store ~id:"ses2" ~parentID:"ghost" ~location
       ());
  drain ();
  (* create_session: new with generated id *)
  Message.set_desc_script [ "gen1" ];
  q_empty ();
  q_rows [ [ some "1" ] ];
  q_empty ();
  q_empty ();
  res_session "create_session_new"
    (Sqlite_store.create_session store ~parentID:"parent1" ~agent:"build"
       ~title:"New" ~location ());
  drain ()

let message_crud store =
  section "message_crud";
  let user = user_msg "msg1" 1000L "hello" in
  let assistant =
    assistant_msg "msg2" 2000L
      [
        Message.Text { text = "hi"; native = None };
        Message.Tool { id = "call1"; name = "bash" };
        Message.Reasoning
          { text = "think"; native = None; time_created = None; time_completed = None };
      ]
  in
  (* append: session missing *)
  q_empty ();
  res_int "append_missing" (Sqlite_store.append_message store "ghost" user);
  drain ();
  (* append user, no drafts *)
  Session_asset.set_script [ [] ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "0" ] ];
  q_rows [ [ some "/work"; none ] ];
  q_empty ();
  res_int "append_user" (Sqlite_store.append_message store "ses1" user);
  drain ();
  (* append assistant with parts + hash draft + file draft *)
  let asset_file = root ^ "/pic.png" in
  write_file asset_file "PNGDATA";
  Session_asset.set_script
    [
      [
        draft ~position:1 ~source:"tool" ~name:"/x/y/pic.png"
          ~call_id:"call1" ~hash:hash_a ~bytes:7 ~text:"cap" "slot1";
        draft ~position:2 ~source:"user" ~candidates:[ root ^ "/missing.png"; asset_file ]
          "slot2";
        draft ~position:3 ~source:"user" ~hash:hash_a "slot3";
      ];
    ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "/work"; none ] ];
  q_empty ();
  res_int "append_assistant" (Sqlite_store.append_message store "ses1" assistant);
  drain ();
  (* append with bad seq row *)
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_int "append_bad_seq" (Sqlite_store.append_message store "ses1" user);
  drain ();
  (* messages desc with parts *)
  q_rows [ [ some "1" ] ];
  q_rows
    [
      [
        some "msg2";
        some "ses1";
        some "assistant";
        some "1";
        some
          "{\"time\":{\"created\":2000},\"agent\":\"build\",\"model\":{\"id\":\"m1\",\"providerID\":\"prov\"},\"content\":[{\"type\":\"text\",\"text\":\"inline\"}]}";
      ];
      [
        some "msg1";
        some "ses1";
        some "user";
        some "0";
        some "{\"time\":{\"created\":1000},\"text\":\"hello\"}";
      ];
    ];
  q_rows
    [
      [ some "{\"type\":\"text\",\"text\":\"hi\"}" ];
      [ some "{\"type\":\"tool\",\"id\":\"call1\",\"name\":\"bash\"}" ];
    ];
  q_empty ();
  (match Sqlite_store.messages store "ses1" () with
   | Ok messages ->
       out "messages" (String.concat ";" (List.map message_text messages))
   | Error e -> out "messages" ("err:" ^ err_text e));
  drain ();
  (* messages asc limit type *)
  q_rows [ [ some "1" ] ];
  q_empty ();
  (match
     Sqlite_store.messages store "ses1" ~order:Session_store.Asc ~limit:5
       ~type_:"user" ()
   with
   | Ok messages -> out_int "messages_filtered" (List.length messages)
   | Error e -> out "messages_filtered" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  (match Sqlite_store.messages store "ghost" () with
   | Ok _ -> out "messages_missing" "ok"
   | Error e -> out "messages_missing" ("err:" ^ err_text e));
  drain ();
  (* get_message *)
  q_rows
    [
      [
        some "msg1";
        some "ses1";
        some "user";
        some "0";
        some "{\"time\":{\"created\":1000},\"text\":\"hello\"}";
      ];
    ];
  q_empty ();
  (match Sqlite_store.get_message store "msg1" with
   | Ok (Some (session_id, message)) ->
       out "get_message" (session_id ^ "|" ^ message_text message)
   | Ok None -> out "get_message" "none"
   | Error e -> out "get_message" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  (match Sqlite_store.get_message store "nope" with
   | Ok None -> out "get_message_none" "none"
   | Ok (Some _) -> out "get_message_none" "some"
   | Error e -> out "get_message_none" ("err:" ^ err_text e));
  drain ();
  q_rows [ [ some "msg1"; none; some "user"; some "0"; some "{}" ] ];
  (match Sqlite_store.get_message store "msg1" with
   | Ok _ -> out "get_message_bad" "ok"
   | Error e -> out "get_message_bad" ("err:" ^ err_text e));
  drain ();
  (* decode errors via messages: bad data json, non-object, bad part *)
  q_rows [ [ some "1" ] ];
  q_rows
    [ [ some "msgX"; some "ses1"; some "user"; some "0"; some "{bad" ] ];
  q_empty ();
  (match Sqlite_store.messages store "ses1" () with
   | Ok _ -> out "messages_bad_data" "ok"
   | Error e -> out "messages_bad_data" ("err:" ^ err_text e));
  drain ();
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "msgX"; some "ses1"; some "user"; some "0"; some "[1]" ] ];
  q_empty ();
  (match Sqlite_store.messages store "ses1" () with
   | Ok _ -> out "messages_non_object" "ok"
   | Error e -> out "messages_non_object" ("err:" ^ err_text e));
  drain ();
  q_rows [ [ some "1" ] ];
  q_rows
    [
      [
        some "msgX";
        some "ses1";
        some "assistant";
        some "0";
        some "{\"time\":{\"created\":5},\"agent\":\"b\",\"model\":{\"id\":\"m\",\"providerID\":\"p\"},\"content\":[]}";
      ];
    ];
  q_rows [ [ none ] ];
  (match Sqlite_store.messages store "ses1" () with
   | Ok _ -> out "messages_bad_part" "ok"
   | Error e -> out "messages_bad_part" ("err:" ^ err_text e));
  drain ();
  (* update_message absent / present *)
  q_empty ();
  res_bool "update_message_absent"
    (Sqlite_store.update_message store "ses1" user);
  drain ();
  Session_asset.set_script [ [] ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "3" ] ];
  q_rows [ [ some hash_b ] ];
  q_rows [ [ some "/work"; none ] ];
  q_empty ();
  (* release_blob_files: BEGIN, hash_b row query, COMMIT *)
  q_empty ();
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_bool "update_message" (Sqlite_store.update_message store "ses1" assistant);
  drain ();
  (* delete_message absent / present with hash release (no row: file removed) *)
  q_empty ();
  res_bool "delete_message_absent" (Sqlite_store.delete_message store "nope");
  drain ();
  let blob_file = root ^ "/blobs/" ^ hash_b in
  Sqlite_store.mkdir_p (root ^ "/blobs");
  write_file blob_file "blobbytes";
  Sqlite_store.set_media_blob store ~enabled:false
    ~blob_dir:(Some (root ^ "/blobs"));
  q_rows [ [ some "1" ] ];
  q_rows [ [ some hash_b ] ];
  q_empty ();
  q_empty ();
  q_empty ();
  q_empty ();
  res_bool "delete_message" (Sqlite_store.delete_message store "msg2");
  drain ();
  fs_state "fs_blob_released" blob_file;
  out "blob_dir_of_custom" (Sqlite_store.blob_dir_of store);
  Sqlite_store.set_media_blob store ~enabled:false ~blob_dir:None;
  out "blob_dir_of_default" (Sqlite_store.blob_dir_of store);
  drain ()

let media_blob store =
  section "media_blob";
  Sqlite_store.set_media_blob store ~enabled:true
    ~blob_dir:(Some (root ^ "/blobs"));
  let user =
    user_msg
      ~files:
        [ Message.Object [ ("uri", Message.String ("media:" ^ hash_a)) ] ]
      "msgM" 3000L "with media"
  in
  (* externalize ok: refs + one staged blob, one ref without blob *)
  Session_blob.set_script
    [
      Session_blob.Ext_ok
        {
          refs =
            [ (hash_a, "image/png", Some "pic.png"); (hash_c, "image/jpeg", None) ];
          blobs =
            [
              {
                hash = hash_a;
                bytes = "PNGDATA";
                mime = "image/png";
                name = Some "pic.png";
              };
            ];
        };
    ];
  Message.set_desc_script [ "blobid1"; "blobid2" ];
  Session_asset.set_script [ [] ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "5" ] ];
  q_rows [ [ some "/work"; none ] ];
  q_empty ();
  res_int "append_media" (Sqlite_store.append_message store "ses1" user);
  drain ();
  (* externalize error *)
  Session_blob.set_script [ Session_blob.Ext_error "stage failed" ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "6" ] ];
  res_int "append_media_error" (Sqlite_store.append_message store "ses1" user);
  drain ();
  Sqlite_store.set_media_blob store ~enabled:false ~blob_dir:None;
  (* release_blob_files: invalid hash skipped, valid with row kept,
     valid without row removed, nested in transaction *)
  let keep_file = root ^ "/blobs/" ^ hash_a in
  write_file keep_file "keep";
  q_empty ();
  q_rows [ [ some "1" ] ];
  q_empty ();
  Sqlite_store.release_blob_files store [ "not-a-hash"; hash_a ];
  out "release_kept" "done";
  drain ();
  fs_state "fs_blob_kept" keep_file;
  q_empty ();
  q_empty ();
  q_empty ();
  Sqlite_store.release_blob_files store [ hash_a ];
  out "release_removed" "done";
  drain ();
  fs_state "fs_blob_removed" keep_file;
  (* referenced_hashes error -> [] *)
  q_err [ "boom" ];
  out "referenced_hashes_err"
    (String.concat "," (Sqlite_store.referenced_hashes store "r.session_id = X"));
  drain ()

let asset_row_fields id seq position =
  [
    some id;
    some "ses1";
    some "msg2";
    some (string_of_int seq);
    some (string_of_int position);
    some "call1";
    some "tool";
    some "file";
    some "image/png";
    some "pic.png";
    some ("sha256:" ^ hash_a);
    some "blob1";
    none;
    none;
    some "7";
    some "10";
    some "20";
    none;
    some "cap";
    some "2000";
    some "2000";
  ]

let asset_text (r : Sqlite_store.asset_row) =
  Printf.sprintf "%s|%s|%s|seq=%d|pos=%d|call=%s|%s|%s|%s|name=%s|key=%s|blob=%s|path=%s|env=%s|bytes=%s|w=%s|h=%s|dur=%s|text=%s|%Ld|%Ld"
    r.asset_id r.asset_session_id r.asset_message_id r.asset_seq
    r.asset_position
    (Option.value r.asset_call_id ~default:"<none>")
    r.asset_source r.asset_type r.asset_mime
    (Option.value r.asset_name ~default:"<none>")
    r.asset_key
    (Option.value r.asset_blob_id ~default:"<none>")
    (Option.value r.asset_path ~default:"<none>")
    (Option.value r.asset_environment_id ~default:"<none>")
    (match r.asset_bytes with None -> "<none>" | Some v -> string_of_int v)
    (match r.asset_width with None -> "<none>" | Some v -> string_of_int v)
    (match r.asset_height with None -> "<none>" | Some v -> string_of_int v)
    (match r.asset_duration_ms with
     | None -> "<none>"
     | Some v -> string_of_int v)
    (Option.value r.asset_text ~default:"<none>")
    r.asset_time_created r.asset_time_updated

let assets store =
  section "assets";
  (* respawn pragma after referenced_hashes error *)
  q_empty ();
  q_rows
    [
      asset_row_fields "msg2:slot1" 1 1;
      [ some "bad" ];
      asset_row_fields "msg2:slot2" 1 2;
    ];
  (match Sqlite_store.list_session_assets store "ses1" with
   | Ok rows -> out "list_session_assets" (String.concat ";" (List.map asset_text rows))
   | Error e -> out "list_session_assets" ("err:" ^ err_text e));
  drain ();
  out_bool "asset_row_equal"
    (match
       ( Sqlite_store.asset_row_of_columns (asset_row_fields "a" 1 1),
         Sqlite_store.asset_row_of_columns (asset_row_fields "a" 1 1) )
     with
     | Some a, Some b -> Sqlite_store.asset_row_equal a b
     | _ -> false);
  (* session_environment_ready variants *)
  q_rows [ [ none ] ];
  out_bool "env_ready_local" (Sqlite_store.session_environment_ready store "ses1");
  drain ();
  q_rows [ [ some "ws1" ] ];
  out_bool "env_ready_workspace"
    (Sqlite_store.session_environment_ready store "ses1");
  drain ();
  q_empty ();
  out_bool "env_ready_missing" (Sqlite_store.session_environment_ready store "x");
  drain ();
  (* catch_up: no messages, no watermark *)
  q_empty ();
  q_rows [ [ some "0" ] ];
  q_rows [ [ none ] ];
  q_rows [ [ none ] ];
  q_empty ();
  (match Sqlite_store.catch_up_session_assets store "ses1" with
   | Ok diff ->
       out "catch_up_empty"
         (Printf.sprintf "added=%d updated=%d removed=%d"
            (List.length diff.added) (List.length diff.updated)
            (List.length diff.removed))
   | Error e -> out "catch_up_empty" ("err:" ^ err_text e));
  drain ();
  (* catch_up full: before rows, 1 message, inserts, after rows *)
  Session_asset.set_script
    [ [ draft ~position:1 ~hash:hash_a ~bytes:7 "slot1" ] ];
  q_rows [ asset_row_fields "old:slot" 0 1 ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "0" ] ];
  q_rows [ [ some "1" ] ];
  q_rows
    [
      [
        some "msg2";
        some "ses1";
        some "assistant";
        some "1";
        some "{\"time\":{\"created\":2000},\"agent\":\"build\",\"model\":{\"id\":\"m1\",\"providerID\":\"prov\"},\"content\":[]}";
      ];
    ];
  (* undecodable check: decode_message_row parts query *)
  q_empty ();
  (* inserts: decode again parts query + asset_rows directory query *)
  q_empty ();
  q_rows [ [ some "/work"; none ] ];
  q_empty ();
  q_rows [ asset_row_fields "msg2:slot1" 1 1 ];
  (match Sqlite_store.catch_up_session_assets store "ses1" with
   | Ok diff ->
       out "catch_up_full"
         (Printf.sprintf "added=[%s] updated=[%s] removed=[%s]"
            (String.concat "," (List.map (fun r -> r.Sqlite_store.asset_id) diff.added))
            (String.concat "," (List.map (fun r -> r.Sqlite_store.asset_id) diff.updated))
            (String.concat "," (List.map (fun r -> r.Sqlite_store.asset_id) diff.removed)))
   | Error e -> out "catch_up_full" ("err:" ^ err_text e));
  drain ();
  (* catch_up follow: watermark (1,1), count 1, no new messages,
     unchecked check finds none pending -> early return *)
  q_rows [ asset_row_fields "msg2:slot1" 1 1 ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "1" ] ];
  q_empty ();
  (* session_unchecked_message_ids: directory query + messages query *)
  q_rows [ [ some "/work"; none ] ];
  q_empty ();
  (match Sqlite_store.catch_up_session_assets store "ses1" with
   | Ok diff ->
       out "catch_up_follow_idle"
         (Printf.sprintf "added=%d updated=%d removed=%d"
            (List.length diff.added) (List.length diff.updated)
            (List.length diff.removed))
   | Error e -> out "catch_up_follow_idle" ("err:" ^ err_text e));
  drain ();
  (* unchecked ids: workspace session with candidates, corrupt row *)
  Session_asset.set_script
    [
      [ draft ~candidates:[ "/nope.png" ] "slotW" ];
      [];
    ];
  q_rows [ [ some "/work"; some "ws1" ] ];
  q_rows
    [
      [
        some "msgW";
        some "ses1";
        some "user";
        some "0";
        some "{\"time\":{\"created\":1000},\"text\":\"hi\"}";
      ];
      [ some "msgBad"; some "ses1"; some "user"; some "1"; some "{bad" ];
    ];
  q_empty ();
  q_empty ();
  out "unchecked_ids"
    (String.concat "," (Sqlite_store.session_unchecked_message_ids store "ses1"));
  drain ();
  (* find_asset_file_with scripted checks *)
  let check_script =
    ref [ `Absent; `Found ("/found.png", 42) ]
  in
  let check _ =
    match !check_script with
    | next :: rest ->
        check_script := rest;
        next
    | [] -> `Absent
  in
  out "find_asset_found"
    (match
       Sqlite_store.find_asset_file_with ~check ~timeout_ms:1000
         [ "/a.png"; "/b.png" ]
     with
     | Sqlite_store.Asset_found (path, size) ->
         path ^ ":" ^ string_of_int size
     | Asset_absent -> "absent"
     | Asset_unchecked -> "unchecked");
  out "find_asset_absent"
    (match
       Sqlite_store.find_asset_file_with ~check:(fun _ -> `Absent)
         ~timeout_ms:1000 [ "/a.png" ]
     with
     | Sqlite_store.Asset_found _ -> "found"
     | Asset_absent -> "absent"
     | Asset_unchecked -> "unchecked");
  out "find_asset_failed"
    (match
       Sqlite_store.find_asset_file_with ~check:(fun _ -> `Failed)
         ~timeout_ms:1000 [ "/a.png" ]
     with
     | Sqlite_store.Asset_found _ -> "found"
     | Asset_absent -> "absent"
     | Asset_unchecked -> "unchecked");
  out "find_asset_exn"
    (match
       Sqlite_store.find_asset_file_with
         ~check:(fun _ -> raise (Failure "boom"))
         ~timeout_ms:1000 [ "/a.png" ]
     with
     | Sqlite_store.Asset_found _ -> "found"
     | Asset_absent -> "absent"
     | Asset_unchecked -> "unchecked");
  out "find_asset_timeout"
    (match
       Sqlite_store.find_asset_file_with
         ~check:(fun _ ->
           Thread.delay 0.2;
           `Found ("/slow.png", 1))
         ~timeout_ms:10 [ "/slow.png" ]
     with
     | Sqlite_store.Asset_found _ -> "found"
     | Asset_absent -> "absent"
     | Asset_unchecked -> "unchecked");
  (* asset_file_check real fs *)
  out "asset_file_check_reg"
    (match Sqlite_store.asset_file_check (root ^ "/pic.png") with
     | `Found (path, size) -> path ^ ":" ^ string_of_int size
     | `Absent -> "absent"
     | `Failed -> "failed");
  out "asset_file_check_dir"
    (match Sqlite_store.asset_file_check root with
     | `Found _ -> "found"
     | `Absent -> "absent"
     | `Failed -> "failed");
  out "asset_file_check_missing"
    (match Sqlite_store.asset_file_check (root ^ "/nope.png") with
     | `Found _ -> "found"
     | `Absent -> "absent"
     | `Failed -> "failed");
  out_int "asset_check_timeout_ms" Sqlite_store.asset_check_timeout_ms;
  drain ()

let save_remove store =
  section "save_remove";
  let session = mk_session () in
  let m1 = user_msg "msg1" 1000L "hello" in
  let m2 = assistant_msg "msg2" 2000L [ Message.Text { text = "hi"; native = None } ] in
  session.messages_rev <- [ m2; m1 ];
  (* first save: put exists+update, referenced hashes, asset dirs x2, exec *)
  Session_asset.set_script [ []; [] ];
  q_rows [ [ some "1" ] ];
  q_empty ();
  q_rows [ [ some hash_b ] ];
  q_rows [ [ some "/work"; none ] ];
  q_rows [ [ some "/work"; none ] ];
  q_empty ();
  q_empty ();
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_session "save_session_first"
    (Sqlite_store.save_session store ~location session);
  drain ();
  (* unchanged save: only put_session *)
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_session "save_session_unchanged"
    (Sqlite_store.save_session store ~location session);
  drain ();
  (* seq-only reorder *)
  session.messages_rev <- [ m1; m2 ];
  q_rows [ [ some "1" ] ];
  q_empty ();
  q_empty ();
  res_session "save_session_reorder"
    (Sqlite_store.save_session store ~location session);
  drain ();
  (* changed m2 (new uid), deleted m1, added m3 *)
  let m2' = assistant_msg "msg2" 2000L [ Message.Text { text = "hi2"; native = None } ] in
  let m3 = user_msg "msg3" 3000L "third" in
  session.messages_rev <- [ m3; m2' ];
  Session_asset.set_script [ []; [] ];
  q_rows [ [ some "1" ] ];
  q_empty ();
  q_empty ();
  q_rows [ [ some "/work"; none ] ];
  q_rows [ [ some "/work"; none ] ];
  q_empty ();
  res_session "save_session_changed"
    (Sqlite_store.save_session store ~location session);
  drain ();
  (* get_session loads history and reseeds cache; save unchanged *)
  q_rows [ session_row () ];
  q_rows [ [ some "1" ] ];
  q_rows
    [
      [
        some "msg1";
        some "ses1";
        some "user";
        some "0";
        some "{\"time\":{\"created\":1000},\"text\":\"hello\"}";
      ];
    ];
  q_empty ();
  (match Sqlite_store.get_session store "ses1" with
   | Ok (Some loaded) ->
       out "get_session" (session_text loaded);
       q_rows [ [ some "1" ] ];
       q_empty ();
       res_session "save_session_loaded_unchanged"
         (Sqlite_store.save_session store ~location loaded)
   | Ok None -> out "get_session" "none"
   | Error e -> out "get_session" ("err:" ^ err_text e));
  drain ();
  (* remove_session with descendants *)
  q_rows [ [ some "1" ] ];
  q_rows [ [ some "child1" ]; [ some "child2" ]; [ none ] ];
  q_rows [ [ some hash_b ] ];
  q_empty ();
  q_rows [ [ some hash_c ] ];
  q_empty ();
  q_empty ();
  q_empty ();
  q_rows [ [ some "1" ] ];
  q_empty ();
  q_empty ();
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_unit "remove_session" (Sqlite_store.remove_session store "ses1");
  drain ();
  q_empty ();
  res_unit "remove_session_missing" (Sqlite_store.remove_session store "ghost");
  drain ();
  q_empty ();
  res_unit "delete_session_alias" (Sqlite_store.delete_session store "ghost");
  drain ()

let credential_txn store =
  section "credential";
  let key_value = Credential.Key { key = "sk-1"; metadata = None } in
  let oauth_value =
    Credential.OAuth
      {
        method_id = "m";
        refresh = "r";
        access = "a";
        expires = 123;
        metadata = Some [ ("x", Json.Number "1") ];
      }
  in
  q_rows
    [
      [
        some "cred1";
        some "int1";
        some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}";
        some "1";
        some "100";
      ];
      [ some "legacy"; none; some "default"; some "{}"; none; some "90" ];
      [
        some "cred2";
        some "int2";
        some "work";
        some
          "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":123,\"metadata\":{\"x\":1}}";
        some "0";
        some "110";
      ];
    ];
  (match Sqlite_store.credential_all store with
   | Ok entries ->
       out "credential_all"
         (String.concat ";" (List.map credential_text entries))
   | Error e -> out "credential_all" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  (match Sqlite_store.credential_list store "int1" with
   | Ok entries -> out_int "credential_list" (List.length entries)
   | Error e -> out "credential_list" ("err:" ^ err_text e));
  drain ();
  q_rows
    [
      [
        some "cred1";
        some "int1";
        some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\",\"configuration\":{\"y\":2}}";
        none;
        some "100";
      ];
    ];
  (match Sqlite_store.credential_get store "cred1" with
   | Ok (Some entry) -> out "credential_get" (credential_text entry)
   | Ok None -> out "credential_get" "none"
   | Error e -> out "credential_get" ("err:" ^ err_text e));
  drain ();
  q_rows
    [
      [
        some "credX";
        some "int1";
        some "default";
        some "{\"type\":\"bogus\"}";
        some "1";
        some "100";
      ];
    ];
  (match Sqlite_store.credential_get store "credX" with
   | Ok _ -> out "credential_get_bad_value" "ok"
   | Error e -> out "credential_get_bad_value" ("err:" ^ err_text e));
  drain ();
  q_rows [ [ some "credX"; some "int1" ] ];
  (match Sqlite_store.credential_get store "credX" with
   | Ok _ -> out "credential_get_bad_row" "ok"
   | Error e -> out "credential_get_bad_row" ("err:" ^ err_text e));
  drain ();
  q_rows
    [
      [
        some "cred1";
        some "int1";
        some "default";
        some "{\"type\":\"external\",\"methodID\":\"ext\"}";
        none;
        some "100";
      ];
    ];
  (match Sqlite_store.credential_active store "int1" with
   | Ok (Some entry) -> out "credential_active" (credential_text entry)
   | Ok None -> out "credential_active" "none"
   | Error e -> out "credential_active" ("err:" ^ err_text e));
  drain ();
  (* create: exists *)
  q_rows [ [ some "1" ] ];
  (match
     Sqlite_store.credential_create store ~id:"cred1" ~integration_id:"int1"
       key_value
   with
   | Ok entry -> out "credential_create_exists" (credential_text entry)
   | Error e -> out "credential_create_exists" ("err:" ^ err_text e));
  drain ();
  (* create activating (default), current present *)
  q_empty ();
  q_rows
    [
      [
        some "cred0";
        some "int1";
        some "default";
        some "{\"type\":\"key\",\"key\":\"old\"}";
        some "1";
        some "90";
      ];
    ];
  q_empty ();
  (match
     Sqlite_store.credential_create store ~id:"credNew" ~label:"work"
       ~integration_id:"int1" oauth_value
   with
   | Ok entry -> out "credential_create" (credential_text entry)
   | Error e -> out "credential_create" ("err:" ^ err_text e));
  drain ();
  (* create activate=false with legacy current (active NULL): pin *)
  q_empty ();
  q_rows
    [
      [
        some "credLegacy";
        some "int1";
        some "default";
        some "{\"type\":\"key\",\"key\":\"old\"}";
        none;
        some "90";
      ];
    ];
  q_empty ();
  (match
     Sqlite_store.credential_create store ~id:"credNew2" ~activate:false
       ~integration_id:"int1" key_value
   with
   | Ok entry -> out "credential_create_noactivate" (credential_text entry)
   | Error e -> out "credential_create_noactivate" ("err:" ^ err_text e));
  drain ();
  (* create activate=false, no current: activates; generated id *)
  Message.set_asc_script [ "gen9" ];
  q_empty ();
  q_empty ();
  q_empty ();
  (match
     Sqlite_store.credential_create store ~activate:false
       ~integration_id:"int9" key_value
   with
   | Ok entry -> out "credential_create_first" (credential_text entry)
   | Error e -> out "credential_create_first" ("err:" ^ err_text e));
  drain ();
  (* activate: missing / already / switch *)
  q_empty ();
  res_bool "credential_activate_missing"
    (Sqlite_store.credential_activate store "nope");
  drain ();
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  res_bool "credential_activate_already"
    (Sqlite_store.credential_activate store "cred1");
  drain ();
  q_rows
    [
      [
        some "cred2"; some "int1"; some "work";
        some "{\"type\":\"key\",\"key\":\"sk-2\"}"; some "0"; some "110";
      ];
    ];
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  q_empty ();
  res_bool "credential_activate_switch"
    (Sqlite_store.credential_activate store "cred2");
  drain ();
  (* update: missing / noop / same label / change *)
  q_empty ();
  res_bool "credential_update_missing"
    (Sqlite_store.credential_update store "nope" ~label:"x" ());
  drain ();
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  res_bool "credential_update_noop" (Sqlite_store.credential_update store "cred1" ());
  drain ();
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  res_bool "credential_update_same_label"
    (Sqlite_store.credential_update store "cred1" ~label:"default" ());
  drain ();
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  q_empty ();
  res_bool "credential_update_change"
    (Sqlite_store.credential_update store "cred1" ~label:"renamed"
       ~value:oauth_value ());
  drain ();
  (* remove: missing / legacy / non-active / active with replacement *)
  q_empty ();
  q_empty ();
  res_bool "credential_remove_missing"
    (Sqlite_store.credential_remove store "nope");
  drain ();
  q_rows [ [ some "legacy"; none; some "default"; some "{}"; none; some "90" ] ];
  q_rows [ [ some "1" ] ];
  q_empty ();
  res_bool "credential_remove_legacy"
    (Sqlite_store.credential_remove store "legacy");
  drain ();
  q_rows
    [
      [
        some "cred2"; some "int1"; some "work";
        some "{\"type\":\"key\",\"key\":\"sk-2\"}"; some "0"; some "110";
      ];
    ];
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  q_empty ();
  res_bool "credential_remove_inactive"
    (Sqlite_store.credential_remove store "cred2");
  drain ();
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  q_rows
    [
      [
        some "cred1"; some "int1"; some "default";
        some "{\"type\":\"key\",\"key\":\"sk-1\"}"; some "1"; some "100";
      ];
    ];
  q_empty ();
  q_rows [ [ some "cred2" ] ];
  q_empty ();
  res_bool "credential_remove_active"
    (Sqlite_store.credential_remove store "cred1");
  drain ();
  section "transaction";
  q_empty ();
  q_empty ();
  q_empty ();
  (match
     Sqlite_store.transaction store (fun () ->
         ignore (Sqlite_store.exec store "INSERT INTO t VALUES (1);");
         42)
   with
   | Ok value -> out_int "transaction_ok" value
   | Error e -> out "transaction_ok" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  q_empty ();
  (match
     Sqlite_store.transaction store (fun () ->
         match Sqlite_store.transaction store (fun () -> "inner") with
         | Ok value -> value
         | Error e -> "err:" ^ err_text e)
   with
   | Ok value -> out "transaction_nested" value
   | Error e -> out "transaction_nested" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  q_empty ();
  (match
     Sqlite_store.transaction store (fun () -> raise (Failure "kaboom"))
   with
   | Ok _ -> out "transaction_exn" "ok"
   | Error e -> out "transaction_exn" ("err:" ^ err_text e)
   | exception Failure message -> out "transaction_exn" ("exn:" ^ message));
  drain ();
  q_err [ "cannot start" ];
  (match Sqlite_store.transaction store (fun () -> 1) with
   | Ok value -> out_int "transaction_begin_err" value
   | Error e -> out "transaction_begin_err" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  q_empty ();
  q_err [ "commit failed" ];
  (match Sqlite_store.transaction store (fun () -> 7) with
   | Ok value -> out_int "transaction_commit_err" value
   | Error e -> out "transaction_commit_err" ("err:" ^ err_text e));
  drain ()

let worktree_event store =
  section "worktree";
  (* respawn pragma after commit error *)
  q_empty ();
  q_rows
    [
      [ some "/work/a"; some "git" ];
      [ some "C:/win"; none ];
      [ some "/work/b"; none ];
    ];
  (match Sqlite_store.worktree_list store ~project_id:"proj1" with
   | Ok entries ->
       out "worktree_list"
         (String.concat ";"
            (List.map
               (fun (e : Sqlite_store.worktree_entry) ->
                 e.directory ^ ":"
                 ^ Option.value e.strategy ~default:"<none>")
               entries))
   | Error e -> out "worktree_list" ("err:" ^ err_text e));
  drain ();
  q_rows [ [ some "relative"; none ] ];
  (match Sqlite_store.worktree_list store ~project_id:"proj1" with
   | Ok _ -> out "worktree_list_bad" "ok"
   | Error e -> out "worktree_list_bad" ("err:" ^ err_text e));
  drain ();
  q_rows [ [ some "/work/a"; some "git" ] ];
  (match
     Sqlite_store.worktree_find store ~project_id:"proj1" ~directory:"/work/a"
   with
   | Ok (Some e) -> out "worktree_find" e.directory
   | Ok None -> out "worktree_find" "none"
   | Error e -> out "worktree_find" ("err:" ^ err_text e));
  drain ();
  (match
     Sqlite_store.worktree_find store ~project_id:"proj1" ~directory:"rel"
   with
   | Ok _ -> out "worktree_find_relative" "ok"
   | Error e -> out "worktree_find_relative" ("err:" ^ err_text e));
  drain ();
  q_ok [ enc_row [ some "/work/a" ] ];
  res_bool "worktree_create_strategy"
    (Sqlite_store.worktree_create store ~project_id:"proj1"
       ~directory:"/work/a" ~strategy:"git" ());
  drain ();
  q_ok [ "noise" ];
  res_bool "worktree_create_no_strategy"
    (Sqlite_store.worktree_create store ~project_id:"proj1"
       ~directory:"/work/b" ());
  drain ();
  q_ok [ enc_row [ some "/work/a" ] ];
  res_bool "worktree_create_replace"
    (Sqlite_store.worktree_create store ~project_id:"proj1"
       ~directory:"/work/a" ~strategy:"hg" ~replace:true ());
  drain ();
  q_ok [ enc_row [ some "/work/a" ] ];
  res_bool "worktree_remove"
    (Sqlite_store.worktree_remove store ~project_id:"proj1"
       ~directory:"/work/a");
  drain ();
  q_empty ();
  res_bool "worktree_remove_missing"
    (Sqlite_store.worktree_remove store ~project_id:"proj1"
       ~directory:"/work/zzz");
  drain ();
  section "event";
  q_rows [ [ some "4" ] ];
  out "event_latest_seq"
    (match Sqlite_store.event_latest_seq store "agg1" with
     | Some seq -> string_of_int seq
     | None -> "none");
  drain ();
  q_empty ();
  out "event_latest_none"
    (match Sqlite_store.event_latest_seq store "aggX" with
     | Some seq -> string_of_int seq
     | None -> "none");
  drain ();
  Message.set_asc_script [ "evtgen1" ];
  q_rows [ [ some "4" ] ];
  q_empty ();
  (match
     Sqlite_store.event_append store ~aggregate_id:"agg1" ~type_:"created"
       ~data:(Json.Object [ ("x", Json.Number "1") ])
   with
   | Ok e ->
       out "event_append"
         (Printf.sprintf "%s|%s|seq=%d|%Ld|%s|%s" e.event_id e.aggregate_id
            e.seq e.created e.type_ (Json.to_string e.data))
   | Error e -> out "event_append" ("err:" ^ err_text e));
  drain ();
  Message.set_asc_script [ "evtgen2" ];
  q_empty ();
  q_err [ "insert failed" ];
  (match
     Sqlite_store.event_append store ~aggregate_id:"agg2" ~type_:"created"
       ~data:Json.Null
   with
   | Ok _ -> out "event_append_err" "ok"
   | Error e -> out "event_append_err" ("err:" ^ err_text e));
  drain ();
  q_empty ();
  q_rows
    [
      [ some "evt_1"; some "0"; some "1000"; some "created"; some "{\"x\":1}" ];
      [ some "evt_2"; some "bad"; some "1001"; some "created"; some "{}" ];
      [ some "evt_3"; some "2"; some "bad"; some "created"; some "{bad" ];
      [ some "evt_4"; some "3"; none; some "created"; some "{}" ];
    ];
  out "event_log_read"
    (String.concat ";"
       (List.map
          (fun (e : Sqlite_store.durable_event) ->
            Printf.sprintf "%s|seq=%d|%Ld|%s|%s" e.event_id e.seq e.created
              e.type_ (Json.to_string e.data))
          (Sqlite_store.event_log_read store ~aggregate_id:"agg1" ~after:(-1)
             ())));
  drain ();
  q_rows
    [
      [
        some "evt_1"; some "agg1"; some "0"; some "1000"; some "{\"x\":1}";
      ];
      [
        some "evt_9"; some "agg2"; some "0"; some "1000"; some "null";
      ];
    ];
  out "event_scan_type"
    (String.concat ";"
       (List.map
          (fun (e : Sqlite_store.durable_event) ->
            e.event_id ^ "|" ^ e.aggregate_id)
          (Sqlite_store.event_scan_type store ~type_:"created")));
  drain ();
  q_err [ "boom" ];
  out_int "event_scan_err"
    (List.length (Sqlite_store.event_scan_type store ~type_:"created"));
  drain ()

let instruction_state store =
  section "instruction_state";
  q_empty ();
  q_rows [ [ some "{\"core\":\"h1\",\"gone\":\"h2\",\"bad\":3}" ] ];
  q_rows [ [ some "{\"a\":1}" ] ];
  q_empty ();
  out "instruction_values_load"
    (String.concat ","
       (List.map
          (fun (k, v) -> k ^ "=" ^ Json.to_string v)
          (Sqlite_store.instruction_values_load store "ses1")));
  drain ();
  q_empty ();
  out_int "instruction_values_load_none"
    (List.length (Sqlite_store.instruction_values_load store "nope"));
  drain ();
  q_empty ();
  Sqlite_store.instruction_values_save store "ses1"
    [
      ("core", Json.Object [ ("b", Json.Number "2"); ("a", Json.Number "1") ]);
      ("arr", Json.Array [ Json.Number "1" ]);
    ];
  out "instruction_values_save" "done";
  drain ();
  q_empty ();
  Sqlite_store.instruction_advance_epoch store "ses1" 7;
  out "instruction_advance_epoch" "done";
  drain ();
  (* instruction_at: before epoch / at-or-after through / delta fold *)
  q_rows
    [
      [
        some "5";
        some "10";
        some "{\"core\":\"h1\",\"old\":\"h0\"}";
        some "{\"core\":\"h9\"}";
      ];
    ];
  out "instruction_at_before"
    (match Sqlite_store.instruction_at store "ses1" 3 with
     | None -> "none"
     | Some _ -> "some");
  drain ();
  q_rows
    [
      [
        some "5";
        some "10";
        some "{\"core\":\"h1\"}";
        some "{\"core\":\"h9\"}";
      ];
    ];
  out "instruction_at_through"
    (match Sqlite_store.instruction_at store "ses1" 10 with
     | None -> "none"
     | Some at ->
         Printf.sprintf "%d|%d|%s|%s" at.at_epoch_start at.at_through_seq
           at.at_initial at.at_current);
  drain ();
  q_rows
    [
      [
        some "5";
        some "10";
        some "{\"core\":\"h1\",\"old\":\"h0\"}";
        some "{\"core\":\"h9\"}";
      ];
    ];
  q_rows
    [
      [
        some "6";
        some
          "{\"metadata\":{\"notice\":\"instructions\",\"instructionDelta\":{\"core\":\"h2\",\"old\":\"removed\"}}}";
      ];
      [
        some "8";
        some
          "{\"metadata\":{\"notice\":\"instructions\",\"instructionDelta\":{\"new\":\"h3\"}}}";
      ];
    ];
  out "instruction_at_delta"
    (match Sqlite_store.instruction_at store "ses1" 8 with
     | None -> "none"
     | Some at ->
         Printf.sprintf "%d|%d|%s|%s" at.at_epoch_start at.at_through_seq
           at.at_initial at.at_current);
  drain ();
  q_rows
    [
      [ some "5"; some "10"; some "{\"core\":\"h1\"}"; some "{}" ];
    ];
  q_rows [ [ some "6"; some "{\"metadata\":{}}" ] ];
  out "instruction_at_bad_notice"
    (match Sqlite_store.instruction_at store "ses1" 8 with
     | None -> "none"
     | Some _ -> "some");
  drain ();
  (* fork seed with at-state *)
  q_empty ();
  q_rows [ [ some "{\"core\":\"h9\"}" ] ];
  q_rows
    [
      [ some "5"; some "10"; some "{\"core\":\"h1\"}"; some "{\"core\":\"h9\"}" ];
    ];
  q_empty ();
  Sqlite_store.instruction_fork_seed store ~parent_id:"ses1" ~child_id:"ses2"
    ~copied_seq:10;
  out "instruction_fork_seed" "done";
  drain ();
  (* fork seed without parent state *)
  q_empty ();
  q_empty ();
  Sqlite_store.instruction_fork_seed store ~parent_id:"ghost" ~child_id:"ses3"
    ~copied_seq:(-1);
  out "instruction_fork_seed_none" "done";
  drain ();
  q_rows [ [ some "12" ] ];
  out "message_seq"
    (match Sqlite_store.message_seq store "ses1" "msg1" with
     | Some seq -> string_of_int seq
     | None -> "none");
  drain ();
  q_rows [ [ some "5" ] ];
  out "instruction_epoch_start"
    (match Sqlite_store.instruction_epoch_start store "ses1" with
     | Some seq -> string_of_int seq
     | None -> "none");
  drain ();
  q_rows [ [ some "9" ] ];
  q_empty ();
  out_int "instruction_advance_epoch_current"
    (Sqlite_store.instruction_advance_epoch_current store "ses1");
  drain ()

let stats store =
  section "stats";
  out "stats_compaction_empty"
    (match
       Sqlite_store.stats_compaction_usage store ~session_ids:[] ~from_ms:0
         ~to_ms:100
     with
     | None -> "none"
     | Some _ -> "some");
  q_rows
    [
      [
        some "10"; some "20.5"; none; some "bad"; some "5"; some "1.25";
      ];
    ];
  out "stats_compaction"
    (match
       Sqlite_store.stats_compaction_usage store ~session_ids:[ "ses1"; "ses2" ]
         ~from_ms:100 ~to_ms:200
     with
     | None -> "none"
     | Some u ->
         String.concat ","
           (List.map bits
              [
                u.usage_input;
                u.usage_output;
                u.usage_reasoning;
                u.usage_cache_read;
                u.usage_cache_write;
                u.usage_cost;
              ]));
  drain ();
  q_empty ();
  out "stats_compaction_no_row"
    (match
       Sqlite_store.stats_compaction_usage store ~session_ids:[ "ses1" ]
         ~from_ms:0 ~to_ms:100
     with
     | None -> "none"
     | Some _ -> "some");
  drain ();
  q_rows [ [ some "2" ] ];
  q_rows
    [
      [
        some "1"; some "1"; some "3"; some "4"; some "10"; some "20";
        some "0"; some "5"; some "6"; some "2.5";
      ];
    ];
  out "stats_main"
    (match
       Sqlite_store.stats_main_usage store ~session_ids:[ "ses1"; "ses2" ]
         ~from_ms:0 ~to_ms:1000
     with
     | None -> "none"
     | Some m ->
         Printf.sprintf "%d,%d,%d,%d,%s" m.main_sessions m.main_subagents
           m.main_prompts m.main_steps
           (String.concat ","
              (List.map bits
                 [
                   m.main_input;
                   m.main_output;
                   m.main_reasoning;
                   m.main_cache_read;
                   m.main_cache_write;
                   m.main_cost;
                 ])));
  drain ();
  q_rows [ [ some "1" ] ];
  out "stats_main_absent"
    (match
       Sqlite_store.stats_main_usage store ~session_ids:[ "ses1"; "ses2" ]
         ~from_ms:0 ~to_ms:1000
     with
     | None -> "none"
     | Some _ -> "some");
  drain ();
  q_rows [ [ some "2" ] ];
  q_rows
    [
      [ some "2026-12-20"; some "3" ];
      [ some "2026-12-21"; some "bad" ];
      [ none; some "1" ];
    ];
  out "stats_activity"
    (match
       Sqlite_store.stats_activity store ~session_ids:[ "ses1"; "ses2" ]
         ~from_ms:0 ~to_ms:1000 ~day_expr:"date(m.time_created/1000,'unixepoch')"
     with
     | None -> "none"
     | Some rows ->
         String.concat ","
           (List.map (fun (day, steps) -> day ^ "=" ^ string_of_int steps) rows));
  drain ();
  q_rows [ [ some "1" ] ];
  q_rows
    [
      [
        some "prov"; some "m1"; some "high"; some "4"; some "10";
        some "20"; some "0"; some "5"; some "6"; some "2.5";
      ];
      [
        some "prov"; some "m2"; none; some "1"; some "1"; some "2";
        some "0"; some "0"; some "0"; some "0.5";
      ];
      [ none; some "mx"; none; some "1"; none; none; none; none; none; none ];
    ];
  out "stats_models"
    (match
       Sqlite_store.stats_models store ~session_ids:[ "ses1" ] ~from_ms:0
         ~to_ms:1000
     with
     | None -> "none"
     | Some models ->
         String.concat ";"
           (List.map
              (fun (m : Sqlite_store.stats_model) ->
                Printf.sprintf "%s/%s/%s steps=%d in=%s cost=%s"
                  m.model_provider m.model_id
                  (Option.value m.model_variant ~default:"<none>")
                  m.model_steps (bits m.model_input) (bits m.model_cost))
              models));
  drain ();
  q_rows [ [ some "1" ] ];
  q_rows
    [
      [
        some "bash"; some "5"; some "3"; some "1"; some "1";
        some "100,200.5,bad,300";
      ];
      [ some ""; some "2"; some "2"; some "0"; some "0"; none ];
      [ none; some "1"; some "0"; some "0"; some "1"; some "" ];
    ];
  out "stats_tools"
    (match
       Sqlite_store.stats_tools store ~session_ids:[ "ses1" ] ~from_ms:0
         ~to_ms:1000
     with
     | None -> "none"
     | Some tools ->
         String.concat ";"
           (List.map
              (fun (t : Sqlite_store.stats_tool) ->
                Printf.sprintf "%s calls=%d ok=%d err=%d un=%d dur=%s"
                  (Option.value t.tool_name ~default:"<none>")
                  t.tool_calls t.tool_succeeded t.tool_failed t.tool_unfinished
                  (String.concat "," (List.map bits t.tool_durations)))
              tools));
  drain ();
  out_bool "stats_sessions_present_empty"
    (Sqlite_store.stats_sessions_present store []);
  drain ()

let () =
  pure ();
  ignore (lifecycle ());
  (* blob_dir_of on a :memory: store, then the main file store
     (file-backed so SQL errors respawn); HOME unset first *)
  q_empty ();
  let mem_store =
    must
      (open_ok "open_mem" (Sqlite_store.open_store ~sqlite3:fake_bin ":memory:"))
  in
  drain ();
  out "blob_dir_of_memory" (Sqlite_store.blob_dir_of mem_store);
  Sqlite_store.close mem_store;
  drain ();
  q_empty ();
  let store =
    must
      (open_ok "open_main"
         (Sqlite_store.open_store ~sqlite3:fake_bin ~schema:false
            (root ^ "/main.db")))
  in
  drain ();
  out "blob_dir_of_file" (Sqlite_store.blob_dir_of store);
  (* unchecked assistant with no HOME: pending_home *)
  section "home_unset";
  Session_asset.set_script [ [] ];
  q_rows [ [ some "/work"; none ] ];
  q_rows
    [
      [
        some "msgA";
        some "ses1";
        some "assistant";
        some "0";
        some "{\"time\":{\"created\":1000},\"agent\":\"build\",\"model\":{\"id\":\"m1\",\"providerID\":\"prov\"},\"content\":[]}";
      ];
    ];
  q_empty ();
  out "unchecked_no_home"
    (String.concat ","
       (Sqlite_store.session_unchecked_message_ids store "ses1"));
  drain ();
  Unix.putenv "HOME" "/home/sq";
  instruction_project store;
  session_crud store;
  message_crud store;
  media_blob store;
  assets store;
  save_remove store;
  credential_txn store;
  worktree_event store;
  instruction_state store;
  stats store;
  Sqlite_store.close store;
  out "close_main" "done";
  drain ();
  section "done"
