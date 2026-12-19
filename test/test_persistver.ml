open Ocaml_opencode_lib

(* Persistence version audit (2026-12-19, after the par66 Marshal
   cache segfault): every on-disk format must survive old-write /
   new-read. Marshal exists only in catalog_fetch (schema-tagged,
   shape-checked, covered by test_memfix2); everything else is
   JSON (tolerant decode) or SQLite. The SQLite risk class is
   column drift: bootstrap schema_sql creates fresh databases and
   marks every migration completed, while existing databases only
   get pending migration bodies -- a column added to schema_sql
   without a migration would be missing on every old database and
   INSERTs referencing it would fail. Invariant: the column set
   produced by replaying all migrations on an empty database must
   cover the bootstrap column set. *)

let get_ok = function
  | Ok value -> value
  | Error error -> failwith (Sqlite_store.error_to_string error)

let root =
  Filename.concat (Filename.get_temp_dir_name ())
    (Printf.sprintf "lion-persistver-%d" (Unix.getpid ()))

let mkdir_p dir =
  let rec go path =
    if path = "" || path = "." || Sys.file_exists path then ()
    else begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go dir

let columns db =
  get_ok
    (Sqlite_store.query db [ "m.name"; "p.name" ]
       "FROM sqlite_master m JOIN pragma_table_info(m.name) p \
        WHERE m.type = 'table' AND m.name NOT LIKE 'sqlite_%' \
        ORDER BY m.name, p.name")
  |> List.filter_map (function
       | [ Some table; Some column ] -> Some (table ^ "." ^ column)
       | _ -> None)

let () =
  mkdir_p root;
  let data_dir = Filename.concat root "data" in
  mkdir_p data_dir;
  (* Bootstrap path: fresh database, full schema_sql. *)
  let boot_path = Filename.concat root "boot.db" in
  let boot = get_ok (Sqlite_store.open_store boot_path) in
  let boot_columns = columns boot in
  Sqlite_store.close boot;
  (* Migration path: empty database, replay every migration body. *)
  let mig_path = Filename.concat root "mig.db" in
  let mig = get_ok (Sqlite_store.open_store ~schema:false mig_path) in
  let applied = get_ok (Migrations.apply ~data_dir mig) in
  assert (applied = Migrations.ids);
  let mig_columns = columns mig in
  Sqlite_store.close mig;
  let missing =
    List.filter (fun column -> not (List.mem column mig_columns)) boot_columns
  in
  (match missing with
   | [] -> ()
   | _ ->
       failwith
         ("bootstrap columns with no migration (old databases would \
           lack them): " ^ String.concat ", " missing));
  (* Old-database upgrade simulation: a database whose journal
     predates the newest migration must gain its column on open.
     Drop wake_on_restart + its journal row from a bootstrapped
     database, reopen through Store_wiring, column must return. *)
  let old_path = Filename.concat root "old.db" in
  let store =
    match Store_wiring.open_store ~data_dir old_path with
    | Ok store -> store
    | Error error -> failwith (Store_wiring.error_to_string error)
  in
  Store_wiring.close store;
  let raw = get_ok (Sqlite_store.open_store ~schema:false old_path) in
  ignore
    (get_ok
       (Sqlite_store.exec raw
          "ALTER TABLE session_inbox DROP COLUMN wake_on_restart; \
           DELETE FROM migration WHERE id = \
           '20261201211559_inbox_wake_on_restart';"));
  assert (
    not (List.mem "session_inbox.wake_on_restart" (columns raw)));
  Sqlite_store.close raw;
  let store =
    match Store_wiring.open_store ~data_dir old_path with
    | Ok store -> store
    | Error error -> failwith (Store_wiring.error_to_string error)
  in
  Store_wiring.close store;
  let raw = get_ok (Sqlite_store.open_store ~schema:false old_path) in
  assert (List.mem "session_inbox.wake_on_restart" (columns raw));
  Sqlite_store.close raw;
  print_endline "test_persistver ok"
