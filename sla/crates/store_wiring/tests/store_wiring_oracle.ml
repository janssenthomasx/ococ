(* Differential oracle for the store_wiring crate: runs the
   real lib/store_wiring.ml against mirror stubs for
   Sqlite_store / Migrations / Session_store / Session /
   Message / Global_paths (tests/stubs/) plus the real
   Json and Credential modules. The mirror disks are
   scripted identically on both sides; before every file
   open the driver materializes a real sqlite file from
   the mirror disk so Store_wiring.probe reads real
   sqlite3 subprocess output. Mirrors
   store_wiring_harness.sla line for line. *)

open Store_wiring

let join items = String.concat "," items
let opt_str = function None -> "-" | Some value -> value
let opt_i64 = function None -> "-" | Some value -> Int64.to_string value
let bool_str value = if value then "true" else "false"

let model_str = function
  | None -> "-"
  | Some (model : Message.model_ref) ->
      model.Message.id ^ "@" ^ model.Message.providerID

let session_summary (session : Session.t) =
  Printf.sprintf "%s|%s|%s|%s|%s|%s|%s|%s|%Ld|%Ld|%s|%s" session.Session.id
    (opt_str session.Session.parentID)
    session.Session.projectID session.Session.location.directory
    (opt_str session.Session.subpath)
    (opt_str session.Session.title)
    (opt_str session.Session.agent)
    (model_str session.Session.model) session.Session.time_created
    session.Session.time_updated
    (opt_i64 session.Session.time_archived)
    (join (List.map Message.id (Session.history session)))

let print_status label (status : migration_status) =
  Printf.printf "%s status known=%d boot=%s completed=[%s] pending=[%s] unknown=[%s]\n"
    label status.known (bool_str status.bootstrapped) (join status.completed)
    (join status.pending) (join status.unknown)

let print_err label error =
  Printf.printf "%s err %s\n" label (error_to_string error)

let print_result_session label = function
  | Ok session -> Printf.printf "%s ok %s\n" label (session_summary session)
  | Error error -> print_err label error

let print_result_opt_session label = function
  | Ok (Some session) ->
      Printf.printf "%s ok some %s\n" label (session_summary session)
  | Ok None -> Printf.printf "%s ok none\n" label
  | Error error -> print_err label error

let print_result_sessions label = function
  | Ok sessions ->
      Printf.printf "%s ok [%s]\n" label
        (join (List.map (fun s -> s.Session.id) sessions))
  | Error error -> print_err label error

let print_result_unit label = function
  | Ok () -> Printf.printf "%s ok\n" label
  | Error error -> print_err label error

let print_result_bool label = function
  | Ok value -> Printf.printf "%s ok %s\n" label (bool_str value)
  | Error error -> print_err label error

let cred_summary (entry : Credential.entry) =
  Printf.sprintf "%s|%s|%s|%s|%s" entry.Credential.id
    entry.Credential.integration_id entry.Credential.label
    (bool_str entry.Credential.active)
    (Credential.value_to_string entry.Credential.value)

let print_result_cred label = function
  | Ok entry -> Printf.printf "%s ok %s\n" label (cred_summary entry)
  | Error error -> print_err label error

let print_result_opt_cred label = function
  | Ok (Some entry) -> Printf.printf "%s ok some %s\n" label (cred_summary entry)
  | Ok None -> Printf.printf "%s ok none\n" label
  | Error error -> print_err label error

let print_result_creds label = function
  | Ok entries ->
      Printf.printf "%s ok [%s]\n" label (join (List.map cred_summary entries))
  | Error error -> print_err label error

let print_cache label store =
  let ids =
    List.sort String.compare (Session_store.cached_ids store.sessions)
  in
  Printf.printf "%s cache [%s] hydrated=%d\n" label (join ids)
    (Session_store.hydrated_count store.sessions);
  List.iter
    (fun id ->
      match Session_store.cached store.sessions id with
      | Some session ->
          let persisted, evicted =
            match Session_store.entry_state store.sessions id with
            | Some state -> state
            | None -> (false, false)
          in
          Printf.printf "%s cached %s persisted=%s evicted=%s\n" label
            (session_summary session) (bool_str persisted) (bool_str evicted)
      | None -> Printf.printf "%s cached %s missing\n" label id)
    ids

let print_cred_cache label store =
  let entries = Credential.all store.credentials in
  Printf.printf "%s credcache [%s]\n" label
    (join (List.map cred_summary entries));
  let integrations =
    List.sort_uniq String.compare
      (List.map (fun e -> e.Credential.integration_id) entries)
  in
  List.iter
    (fun integration_id ->
      match Credential.active_entry store.credentials integration_id with
      | Some entry ->
          Printf.printf "%s credactive %s=%s\n" label integration_id
            entry.Credential.id
      | None -> Printf.printf "%s credactive %s=-\n" label integration_id)
    integrations

let print_disk label path =
  let module M = Sqlite_store.Mirror in
  Printf.printf "%s tables [%s]\n" label (join (M.tables path));
  Printf.printf "%s journal [%s]\n" label (join (M.journal path));
  List.iter
    (fun row ->
      Printf.printf "%s credrow %s|%s|%s|%s|%Ld|%s\n" label row.Sqlite_store.cid
        (opt_str row.Sqlite_store.cintegration) row.Sqlite_store.clabel
        (match row.Sqlite_store.cactive with
         | None -> "null"
         | Some n -> string_of_int n)
        row.Sqlite_store.ccreated row.Sqlite_store.cvalue)
    (M.creds path);
  List.iter
    (fun row ->
      Printf.printf "%s sessrow %s|%s|%s|%s|%s|%s|%s|%s|%s|%Ld|%Ld|%s|%s\n"
        label row.Sqlite_store.sid (opt_str row.Sqlite_store.sparent)
        row.Sqlite_store.sproject row.Sqlite_store.sdirectory
        (opt_str row.Sqlite_store.spath) row.Sqlite_store.sslug
        row.Sqlite_store.sversion (opt_str row.Sqlite_store.stitle)
        (model_str row.Sqlite_store.smodel) row.Sqlite_store.screated
        row.Sqlite_store.supdated (opt_i64 row.Sqlite_store.sarchived)
        (join
           (List.map
              (fun (seq, m) -> string_of_int seq ^ ":" ^ Message.id m)
              row.Sqlite_store.smsgs)))
    (M.sessions path);
  List.iter
    (fun p ->
      Printf.printf "%s project %s|%s|%Ld|%Ld\n" label p.Sqlite_store.pid
        p.Sqlite_store.pworktree p.Sqlite_store.pcreated p.Sqlite_store.pupdated)
    (M.projects path);
  List.iter
    (fun (key, value) -> Printf.printf "%s kv %s=%s\n" label key value)
    (List.sort (fun (a, _) (b, _) -> String.compare a b) (M.kv path));
  List.iter
    (fun row ->
      Printf.printf "%s instr %s|%s|%s|%s\n" label row.Sqlite_store.isession
        row.Sqlite_store.ikey (opt_str row.Sqlite_store.ivalue)
        (bool_str row.Sqlite_store.iremoved))
    (M.instr path)

let escape_newlines text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (fun c -> if c = '\n' then Buffer.add_string buf "\\n" else Buffer.add_char buf c)
    text;
  Buffer.contents buf

let print_log label path =
  List.iter
    (fun script -> Printf.printf "%s log %s\n" label (escape_newlines script))
    (Sqlite_store.Mirror.log path)

let count_log_containing path needle =
  List.length
    (List.filter
       (fun script -> Sqlite_store.contains script needle)
       (Sqlite_store.Mirror.log path))

(* --- sqlite file materialization for the real probe --- *)

let sql_quote text =
  "'" ^ String.concat "''" (String.split_on_char '\'' text) ^ "'"

let materialize path =
  let module M = Sqlite_store.Mirror in
  (match M.file_state path with
   | Sqlite_store.Absent ->
       (try Sys.remove path with Sys_error _ -> ())
   | Sqlite_store.Zero ->
       let oc = open_out_bin path in
       close_out oc
   | Sqlite_store.Corrupt ->
       let oc = open_out_bin path in
       output_string oc "this is not a sqlite database file at all......";
       close_out oc
   | Sqlite_store.Normal ->
       (try Sys.remove path with Sys_error _ -> ());
       let buf = Buffer.create 1024 in
       List.iter
         (fun table ->
           if table = "migration" then
             Buffer.add_string buf
               "CREATE TABLE \"migration\" (id TEXT PRIMARY KEY, time_completed INTEGER NOT NULL);\n"
           else if table = "__drizzle_migrations" then
             (match M.drizzle path with
              | Sqlite_store.Drizzle_names _ ->
                  Buffer.add_string buf
                    "CREATE TABLE \"__drizzle_migrations\" (id INTEGER PRIMARY KEY, name TEXT);\n"
              | Sqlite_store.Drizzle_created _ ->
                  Buffer.add_string buf
                    "CREATE TABLE \"__drizzle_migrations\" (id INTEGER PRIMARY KEY, created_at INTEGER);\n"
              | Sqlite_store.No_drizzle ->
                  Buffer.add_string buf
                    "CREATE TABLE \"__drizzle_migrations\" (id TEXT);\n")
           else
             Buffer.add_string buf
               ("CREATE TABLE \"" ^ table ^ "\" (id TEXT);\n"))
         (M.tables path);
       List.iter
         (fun id ->
           Buffer.add_string buf
             ("INSERT INTO \"migration\" (id, time_completed) VALUES ("
             ^ sql_quote id ^ ", 1);\n"))
         (M.journal path);
       (match M.drizzle path with
        | Sqlite_store.Drizzle_names names ->
            List.iter
              (function
                | Some name ->
                    Buffer.add_string buf
                      ("INSERT INTO \"__drizzle_migrations\" (name) VALUES ("
                      ^ sql_quote name ^ ");\n")
                | None ->
                    Buffer.add_string buf
                      "INSERT INTO \"__drizzle_migrations\" (name) VALUES (NULL);\n")
              names
        | Sqlite_store.Drizzle_created entries ->
            List.iter
              (fun created ->
                Buffer.add_string buf
                  ("INSERT INTO \"__drizzle_migrations\" (created_at) VALUES ("
                  ^ created ^ ");\n"))
              entries
        | Sqlite_store.No_drizzle -> ());
       let oc = open_out_bin "mat.sql" in
       output_string oc (Buffer.contents buf);
       close_out oc;
       let rc =
         Sys.command
           ("/usr/bin/sqlite3 "
           ^ Filename.quote (Sqlite_store.cli_path path)
           ^ " < mat.sql")
       in
       if rc <> 0 then failwith ("materialize failed for " ^ path))

let open_file ?sqlite3 ?location ?data_dir path =
  materialize path;
  open_store ?sqlite3 ?location ?data_dir path

let print_open label result =
  match result with
  | Ok store ->
      Printf.printf "%s open ok path=%s memory=%s\n" label (path store)
        (bool_str (is_memory store));
      print_status label (migration_status store);
      store
  | Error error ->
      print_err label error;
      failwith ("open failed: " ^ label)

let expect_open label result =
  match result with
  | Ok store -> store
  | Error error -> failwith (label ^ ": " ^ error_to_string error)

let loc_a = default_location "/work/a"

let msg id typ = Message.make ~id ~typ
let key_value key = Credential.Key { key; metadata = None }

(* --- P0: pure surface --- *)

let pure () =
  let e label error = Printf.printf "P0 %s %s\n" label (error_to_string error) in
  e "e1" (Store (Sqlite_store.Sqlite_error "boom"));
  e "e2" (Store (Sqlite_store.Not_found "x1"));
  e "e3" (Store (Sqlite_store.Decode_error "bad row"));
  e "e4" (Store (Sqlite_store.Invalid "nope"));
  e "e5" (Migration_pending []);
  e "e6" (Migration_pending [ "a" ]);
  e "e7" (Migration_pending [ "a"; "b"; "c" ]);
  e "e8" Database_not_empty;
  let sub label tables =
    Printf.printf "P0 %s %s\n" label (bool_str (subset_only tables))
  in
  sub "sub1" [];
  sub "sub2" [ "migration" ];
  sub "sub3" [ "session_v2" ];
  sub "sub4" [ "session" ];
  sub "sub5" [ "migration"; "kv"; "nope" ];
  sub "sub6" subset_tables;
  sub "sub7" [ "_x" ];
  sub "sub8" [ "kv"; "migration"; "kv" ];
  let id1 = List.nth known_migrations 0 in
  let id2 = List.nth known_migrations 1 in
  let id3 = List.nth known_migrations 2 in
  Printf.printf "P0 known count=%d first=%s last=%s\n"
    (List.length known_migrations) id1
    (List.nth known_migrations (List.length known_migrations - 1));
  Printf.printf "P0 subset count=%d [%s]\n" (List.length subset_tables)
    (join subset_tables);
  print_status "P0 st1" (status_of [] true);
  print_status "P0 st2" (status_of [] false);
  print_status "P0 st3" (status_of [ id1; id2; id3 ] false);
  print_status "P0 st4" (status_of known_migrations true);
  print_status "P0 st5"
    (status_of (known_migrations @ [ "2099_future"; "aaa" ]) false);
  print_status "P0 st6"
    (status_of [ "b_unknown"; "a_unknown"; id1; id2 ] false);
  print_status "P0 st7" (status_of [ id1; id1; id2 ] false);
  let loc label ?version directory =
    let location = default_location ?version directory in
    Printf.printf "P0 %s %s|%s|%s|%s|%s|%s\n" label location.project_id
      location.directory location.slug location.version
      (opt_str location.workspace_id) (opt_str location.path)
  in
  loc "loc1" "";
  loc "loc2" "/";
  loc "loc3" "a";
  loc "loc4" "a/b";
  loc "loc5" "a/b/";
  loc "loc6" "/x/y";
  loc "loc7" "a//b";
  loc "loc8" ".";
  loc "loc9" "..";
  loc "loc10" "a/.";
  loc "loc11" "/a//";
  loc "loc12" ~version:"9.9" "/x/y";
  let cli label path =
    Printf.printf "P0 %s %s\n" label (Sqlite_store.cli_path path)
  in
  cli "cli1" ":memory:";
  cli "cli2" "";
  cli "cli3" "-x.db";
  cli "cli4" "a.db";
  cli "cli5" "/-x";
  cli "cli6" "--x";
  cli "cli7" "-";
  let sqlt label text =
    Printf.printf "P0 %s %s\n" label (Sqlite_store.sql_text text)
  in
  sqlt "sql1" "";
  sqlt "sql2" "a";
  sqlt "sql3" "a'b";
  sqlt "sql4" "\xc3\xa9";
  sqlt "sql5" "a\nb";
  sqlt "sql6" "\x00x"

(* --- P1: probe --- *)

let print_probe label result =
  match result with
  | Ok (tables, completed) ->
      Printf.printf "%s probe tables=[%s] completed=%s\n" label (join tables)
        (match completed with
         | None -> "none"
         | Some ids -> "some[" ^ join ids ^ "]")
  | Error error -> print_err label error

let probe_scenarios () =
  let module M = Sqlite_store.Mirror in
  print_probe "P1-1" (probe ~sqlite3:"sqlite3" ":memory:");
  M.set_file_state "p2.db" Sqlite_store.Absent;
  materialize "p2.db";
  print_probe "P1-2" (probe ~sqlite3:"sqlite3" "p2.db");
  M.set_file_state "p3.db" Sqlite_store.Zero;
  materialize "p3.db";
  print_probe "P1-3" (probe ~sqlite3:"sqlite3" "p3.db");
  M.set_tables "p4.db" [ "foo" ];
  M.set_file_state "p4.db" Sqlite_store.Normal;
  materialize "p4.db";
  print_probe "P1-4" (probe ~sqlite3:"sqlite3" "p4.db");
  M.set_tables "p5.db" [ "_embed"; "session_v2"; "_zz" ];
  M.set_file_state "p5.db" Sqlite_store.Normal;
  materialize "p5.db";
  print_probe "P1-5" (probe ~sqlite3:"sqlite3" "p5.db");
  let id1 = List.nth known_migrations 0 in
  let id2 = List.nth known_migrations 1 in
  M.set_tables "p6.db" [ "migration"; "session_v2"; "_x" ];
  M.set_journal "p6.db" [ id2; id1; "unknown9" ];
  M.set_file_state "p6.db" Sqlite_store.Normal;
  materialize "p6.db";
  print_probe "P1-6" (probe ~sqlite3:"sqlite3" "p6.db");
  M.set_file_state "p7.db" Sqlite_store.Corrupt;
  materialize "p7.db";
  print_probe "P1-7" (probe ~sqlite3:"sqlite3" "p7.db");
  print_probe "P1-8" (probe ~sqlite3:"./sig.sh" "p6.db");
  print_probe "P1-9" (probe ~sqlite3:"/nonexistent/sw-sqlite3" "p6.db");
  (* migration table without an id column: second run fails *)
  let rc =
    Sys.command
      "/usr/bin/sqlite3 p10.db \"CREATE TABLE migration (x TEXT);\""
  in
  if rc <> 0 then failwith "p10 setup";
  print_probe "P1-10" (probe ~sqlite3:"sqlite3" "p10.db");
  (* argv shape through the logging wrapper *)
  M.set_tables "-dash.db" [ "migration" ];
  M.set_journal "-dash.db" [ id1 ];
  M.set_file_state "-dash.db" Sqlite_store.Normal;
  materialize "-dash.db";
  (try Sys.remove "argv.log" with Sys_error _ -> ());
  print_probe "P1-11" (probe ~sqlite3:"./wrap.sh" "-dash.db");
  let ic = open_in "argv.log" in
  (try
     while true do
       Printf.printf "P1-11 argv %s\n" (input_line ic)
     done
   with End_of_file -> ());
  close_in ic;
  (try Sys.remove "argv.log" with Sys_error _ -> ());
  print_probe "P1-12" (probe ~sqlite3:"./wrap.sh" "p4.db");
  let ic = open_in "argv.log" in
  (try
     while true do
       Printf.printf "P1-12 argv %s\n" (input_line ic)
     done
   with End_of_file -> ());
  close_in ic

(* --- O: open_store decisions --- *)

let open_scenarios () =
  let module M = Sqlite_store.Mirror in
  let id1 = List.nth known_migrations 0 in
  let id2 = List.nth known_migrations 1 in
  let id3 = List.nth known_migrations 2 in
  let id4 = List.nth known_migrations 3 in
  let id5 = List.nth known_migrations 4 in
  (* O1 fresh bootstrap + reopen *)
  Message.set_now 5000L;
  M.set_file_state "o1.db" Sqlite_store.Absent;
  M.clear_log "o1.db";
  let store = print_open "O1" (open_file ~location:loc_a "o1.db") in
  print_log "O1" "o1.db";
  print_disk "O1" "o1.db";
  print_cred_cache "O1" store;
  Printf.printf "O1 location %s|%s|%s|%s\n"
    (location store).project_id (location store).directory
    (location store).slug (location store).version;
  close store;
  M.clear_log "o1.db";
  let store = print_open "O1R" (open_file ~location:loc_a "o1.db") in
  Printf.printf "O1R begin=%d pragma_off=%d\n"
    (count_log_containing "o1.db" "BEGIN IMMEDIATE;")
    (count_log_containing "o1.db" "PRAGMA foreign_keys = OFF;");
  close store;
  (* O2 memory lifecycle *)
  Message.set_now 5100L;
  let store = print_open "O2" (open_store ~location:loc_a ":memory:") in
  print_result_session "O2 create" (create_session store ~id:"mem1" ());
  close store;
  let store = print_open "O2R" (open_store ~location:loc_a ":memory:") in
  print_result_sessions "O2R list" (list_sessions store ());
  close store;
  (* O3 database-not-empty gate *)
  M.set_tables "o3.db" [ "foo" ];
  M.set_file_state "o3.db" Sqlite_store.Normal;
  (match open_file ~location:loc_a "o3.db" with
   | Ok _ -> Printf.printf "O3 open ok unexpected\n"
   | Error error -> print_err "O3" error);
  M.set_tables "o3.db" [ "foo"; "session" ];
  let store = print_open "O3B" (open_file ~location:loc_a "o3.db") in
  print_disk "O3B" "o3.db";
  close store;
  (* O4 subset schema without journal bootstraps *)
  M.set_tables "o4.db" Sqlite_store.full_tables;
  M.set_file_state "o4.db" Sqlite_store.Normal;
  let store = print_open "O4" (open_file ~location:loc_a "o4.db") in
  close store;
  (* O5 partial upgrade with unknown id *)
  M.set_tables "o5.db" [ "migration"; "session_v2" ];
  M.set_journal "o5.db" [ id1; id2; id3; "20990101000000_future" ];
  M.set_file_state "o5.db" Sqlite_store.Normal;
  M.clear_log "o5.db";
  let store = print_open "O5" (open_file ~location:loc_a "o5.db") in
  Printf.printf "O5 begin=%d pragma_off=%d pragma_on=%d\n"
    (count_log_containing "o5.db" "BEGIN IMMEDIATE;")
    (count_log_containing "o5.db" "PRAGMA foreign_keys = OFF;")
    (count_log_containing "o5.db" "PRAGMA foreign_keys = ON;");
  close store;
  (* O6 empty journal upgrades *)
  M.set_tables "o6.db" [ "migration"; "session_v2" ];
  M.set_journal "o6.db" [];
  M.set_file_state "o6.db" Sqlite_store.Normal;
  let store = print_open "O6" (open_file ~location:loc_a "o6.db") in
  close store;
  (* O7 drizzle name seeding *)
  M.set_tables "o7.db" [ "migration"; "session_v2"; "__drizzle_migrations" ];
  M.set_journal "o7.db" [];
  M.set_drizzle_names "o7.db" [ Some id1; None; Some "2098_unknown_name"; Some id5 ];
  M.set_file_state "o7.db" Sqlite_store.Normal;
  let store = print_open "O7" (open_file ~location:loc_a "o7.db") in
  close store;
  (* O8 drizzle created_at seeding *)
  M.set_tables "o8.db" [ "migration"; "session_v2"; "__drizzle_migrations" ];
  M.set_journal "o8.db" [];
  M.set_drizzle_created "o8.db" [ "1772228279000"; "1769552633000" ];
  M.set_file_state "o8.db" Sqlite_store.Normal;
  let store = print_open "O8" (open_file ~location:loc_a "o8.db") in
  close store;
  (* O9 drizzle created_at unmatched *)
  M.set_tables "o9.db" [ "migration"; "session_v2"; "__drizzle_migrations" ];
  M.set_journal "o9.db" [];
  M.set_drizzle_created "o9.db" [ "1700000000000" ];
  M.set_file_state "o9.db" Sqlite_store.Normal;
  (match open_file ~location:loc_a "o9.db" with
   | Ok _ -> Printf.printf "O9 open ok unexpected\n"
   | Error error -> print_err "O9" error);
  (* O10 migration failure then retry *)
  M.set_tables "o10.db" [ "migration"; "session_v2" ];
  M.set_journal "o10.db" [ id1 ];
  M.set_fail_migrations "o10.db" [ id4 ];
  M.set_file_state "o10.db" Sqlite_store.Normal;
  (match open_file ~location:loc_a "o10.db" with
   | Ok _ -> Printf.printf "O10 open ok unexpected\n"
   | Error error -> print_err "O10" error);
  Printf.printf "O10 journal [%s]\n" (join (M.journal "o10.db"));
  M.set_fail_migrations "o10.db" [];
  let store = print_open "O10R" (open_file ~location:loc_a "o10.db") in
  close store;
  (* O11 bootstrap exec failure *)
  M.set_file_state "o11.db" Sqlite_store.Absent;
  M.set_fail_tags "o11.db" [ "INSERT OR IGNORE INTO \"migration\"" ];
  (match open_file ~location:loc_a "o11.db" with
   | Ok _ -> Printf.printf "O11 open ok unexpected\n"
   | Error error -> print_err "O11" error);
  print_disk "O11" "o11.db";
  M.set_fail_tags "o11.db" [];
  let store = print_open "O11R" (open_file ~location:loc_a "o11.db") in
  close store;
  (* O12 open failures *)
  M.set_file_state "o12.db" Sqlite_store.Absent;
  M.set_fail_open "o12.db" true;
  (match open_file ~location:loc_a "o12.db" with
   | Ok _ -> Printf.printf "O12 open ok unexpected\n"
   | Error error -> print_err "O12" error);
  M.set_fail_open "o12.db" false;
  M.set_file_state "o12.db" Sqlite_store.Corrupt;
  (match open_file ~location:loc_a "o12.db" with
   | Ok _ -> Printf.printf "O12B open ok unexpected\n"
   | Error error -> print_err "O12B" error);
  (* O14 open_default + explicit data_dir *)
  Global_paths.set_current { Global_paths.data = "/data2"; db = ":memory:" };
  let store = print_open "O14" (open_default ~location:loc_a ()) in
  close store;
  M.set_file_state "o14.db" Sqlite_store.Absent;
  M.set_auth "o14.db" "/data2/auth.json"
    (Some "{\"openai\":{\"type\":\"api\",\"key\":\"sk-def\"}}");
  Global_paths.set_current { Global_paths.data = "/data2"; db = "o14.db" };
  let store = print_open "O14B" (open_default ~location:loc_a ()) in
  print_cred_cache "O14B" store;
  close store;
  M.set_file_state "o14c.db" Sqlite_store.Absent;
  M.set_auth "o14c.db" "/data3/auth.json"
    (Some "{\"xai\":{\"type\":\"api\",\"key\":\"sk-x\"}}");
  let store =
    print_open "O14C" (open_file ~location:loc_a ~data_dir:"/data3" "o14c.db")
  in
  print_cred_cache "O14C" store;
  close store;
  Global_paths.set_current { Global_paths.data = "/data"; db = "/data/opencode.db" };
  (* O15 default location + explicit location *)
  M.set_file_state "o15.db" Sqlite_store.Absent;
  let store = print_open "O15" (open_file "o15.db") in
  let cwd = Sys.getcwd () in
  let replace text =
    let n = String.length text and m = String.length cwd in
    let buf = Buffer.create n in
    let i = ref 0 in
    while !i < n do
      if !i + m <= n && String.sub text !i m = cwd then begin
        Buffer.add_string buf "CWD";
        i := !i + m
      end
      else begin
        Buffer.add_char buf text.[!i];
        incr i
      end
    done;
    Buffer.contents buf
  in
  let loc = location store in
  Printf.printf "O15 location %s|%s|%s|%s\n" (replace loc.project_id)
    (replace loc.directory)
    (replace (Filename.concat cwd loc.slug))
    loc.version;
  close store;
  M.set_file_state "o15b.db" Sqlite_store.Absent;
  let explicit =
    {
      Sqlite_store.project_id = "proj9";
      directory = "/work/dir";
      slug = "dir";
      version = "1.2";
      workspace_id = Some "ws1";
      path = Some "sub";
    }
  in
  let store = print_open "O15B" (open_file ~location:explicit "o15b.db") in
  print_result_session "O15B create" (create_session store ~id:"exp1" ());
  print_disk "O15B" "o15b.db";
  close store

(* --- O13: legacy auth.json import matrix --- *)

let legacy_case label ?seed auth =
  let module M = Sqlite_store.Mirror in
  let path = "o13" ^ label ^ ".db" in
  M.set_file_state path Sqlite_store.Absent;
  (match seed with Some f -> f path | None -> ());
  M.set_auth path "/data/auth.json" auth;
  Message.set_now 7000L;
  let store = print_open ("O13" ^ label) (open_file ~location:loc_a path) in
  print_disk ("O13" ^ label) path;
  print_cred_cache ("O13" ^ label) store;
  close store

let legacy_scenarios () =
  let module M = Sqlite_store.Mirror in
  legacy_case "a" None;
  legacy_case "b" (Some "{bad json");
  legacy_case "c" (Some "[1,2]");
  legacy_case "d" (Some "{\"openai\":{\"type\":\"api\",\"key\":\"sk-1\"}}");
  legacy_case "e"
    (Some
       "{\"openai\":{\"type\":\"oauth\",\"refresh\":\"r1\",\"access\":\"a1\",\"expires\":123,\"accountId\":\"acc1\"}}");
  legacy_case "f"
    (Some
       "{\"github-copilot\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":0}}");
  legacy_case "g"
    (Some
       "{\"acme\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":9,\"enterpriseUrl\":\"https://e.example\"},\"bad\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":9,\"accountId\":5}}");
  legacy_case "h"
    (Some
       "{\"n1\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":-5},\"n2\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":1.5},\"n3\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":\"123\"}}");
  legacy_case "i"
    (Some
       "{\"m1\":{\"type\":\"api\",\"key\":\"k\",\"metadata\":{\"k\":\"v\",\"n\":2}},\"m2\":{\"type\":\"api\",\"key\":\"k2\",\"metadata\":{\"a\":\"1\",\"b\":\"2\"}}}");
  legacy_case "j"
    (Some "{\"wk\":{\"type\":\"wellknown\",\"key\":\"k\",\"token\":\"tok\"}}");
  legacy_case "j2"
    ~seed:(fun path -> M.set_kv path "wellknown:sources" "[\"old\",\"wk\"]")
    (Some "{\"wk\":{\"type\":\"wellknown\",\"key\":\"k\",\"token\":\"tok\"}}");
  legacy_case "k"
    (Some
       "{\"openai///\":{\"type\":\"api\",\"key\":\"sk-s\"},\"///\":{\"type\":\"api\",\"key\":\"sk-none\"}}");
  legacy_case "l"
    ~seed:(fun path ->
      M.add_cred path ~id:"pre1" ~integration:(Some "openai") ~label:"Old"
        ~value:"{\"type\":\"key\",\"key\":\"old\"}" ~active:(Some 1)
        ~created:10L)
    (Some
       "{\"openai\":{\"type\":\"api\",\"key\":\"sk-new\"},\"xai\":{\"type\":\"api\",\"key\":\"sk-x\"}}");
  legacy_case "m"
    (Some
       "{\"openai\":{\"type\":\"api\",\"key\":\"k1\"},\"openai/\":{\"type\":\"api\",\"key\":\"k2\"}}");
  legacy_case "n"
    (Some
       "{\"x\":{\"type\":\"weird\"},\"y\":\"str\",\"z\":{\"key\":\"k\"},\"w\":{\"type\":\"api\"}}");
  legacy_case "o"
    (Some
       "{\"opencode\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":5},\"xai\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":6},\"other\":{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":7,\"accountId\":\"a1\",\"enterpriseUrl\":\"u1\"}}")

(* --- S: session adapter flow --- *)

let session_scenarios () =
  let module M = Sqlite_store.Mirror in
  Message.set_now 100L;
  M.set_file_state "s1.db" Sqlite_store.Absent;
  let store = print_open "S1" (open_file ~location:loc_a "s1.db") in
  print_result_session "S1 create-gen" (create_session store ());
  Message.set_now 200L;
  print_result_session "S1 create-mine"
    (create_session store ~id:"mine" ~title:"Hello World" ~agent:"build"
       ~model:{ Message.id = "m1"; providerID = "prov" } ());
  print_result_session "S1 create-mine-again"
    (create_session store ~id:"mine" ~title:"Other" ());
  Session_store.forget store.sessions "mine";
  print_result_session "S1 create-mine-recorded"
    (create_session store ~id:"mine" ~title:"Other" ());
  Message.set_now 205L;
  print_result_session "S1 create-child"
    (create_session store ~parentID:"mine" ~title:"Child One" ());
  print_result_session "S1 create-ghost-parent"
    (create_session store ~parentID:"ghost" ());
  print_result_opt_session "S1 get-mine" (get_session store "mine");
  print_result_opt_session "S1 get-ghost" (get_session store "ghost");
  let append label sid m =
    match append_message store sid m with
    | Ok seq -> Printf.printf "%s ok seq=%d\n" label seq
    | Error error -> print_err label error
  in
  Message.set_now 210L;
  append "S1 append-u1" "mine" (msg "u1" "user");
  Message.set_now 220L;
  append "S1 append-a1" "mine" (msg "a1" "assistant");
  Message.set_now 230L;
  append "S1 append-u2" "mine" (msg "u2" "user");
  append "S1 append-ghost" "ghost" (msg "g1" "user");
  print_result_opt_session "S1 get-mine2" (get_session store "mine");
  let print_messages label result =
    match result with
    | Ok messages ->
        Printf.printf "%s ok [%s]\n" label
          (join (List.map Message.id messages))
    | Error error -> print_err label error
  in
  print_messages "S1 msgs-desc" (messages store "mine" ());
  print_messages "S1 msgs-asc"
    (messages store "mine" ~order:Session_store.Asc ());
  print_messages "S1 msgs-limit2" (messages store "mine" ~limit:2 ());
  print_messages "S1 msgs-user" (messages store "mine" ~type_:"user" ());
  print_messages "S1 msgs-ghost" (messages store "ghost" ());
  (* put_session flow *)
  Message.set_now 300L;
  let draft = Session.create ~title:"Draft" "draft1" in
  print_result_session "S1 put-draft" (put_session store draft);
  Message.set_now 310L;
  ignore (Session.add_message draft (msg "m9" "user"));
  print_result_session "S1 put-draft2" (put_session store draft);
  print_result_opt_session "S1 get-draft" (get_session store "draft1");
  (* DB list surface *)
  print_result_sessions "S1 list" (list_sessions store ());
  print_result_sessions "S1 list-asc"
    (list_sessions store ~order:Session_store.Asc ());
  print_result_sessions "S1 list-root"
    (list_sessions store ~parent:Session_store.Root ());
  print_result_sessions "S1 list-parent"
    (list_sessions store ~parent:(Session_store.Parent "mine") ());
  print_result_sessions "S1 children" (children store "mine");
  print_result_sessions "S1 list-search"
    (list_sessions store ~search:"hello" ());
  print_result_sessions "S1 list-search-upper"
    (list_sessions store ~search:"HELLO" ());
  print_result_sessions "S1 list-search-under"
    (list_sessions store ~search:"h_llo" ());
  print_result_sessions "S1 list-search-pct"
    (list_sessions store ~search:"%world%" ());
  print_result_sessions "S1 list-search-empty"
    (list_sessions store ~search:"" ());
  print_result_sessions "S1 list-search-draft"
    (list_sessions store ~search:"draft" ());
  print_result_sessions "S1 list-search-none"
    (list_sessions store ~search:"zzz" ());
  print_result_sessions "S1 list-dir"
    (list_sessions store ~directory:"/work/a" ());
  print_result_sessions "S1 list-dir-none"
    (list_sessions store ~directory:"/nope" ());
  print_result_sessions "S1 list-project"
    (list_sessions store ~project_id:"global:/work/a" ());
  print_result_sessions "S1 list-arch-false"
    (list_sessions store ~archived:false ());
  let child_id =
    match list_sessions store ~parent:(Session_store.Parent "mine") () with
    | Ok (child :: _) -> child.Session.id
    | _ -> failwith "child missing"
  in
  M.update_session "s1.db" child_id (fun row ->
      { row with Sqlite_store.sarchived = Some 999L });
  print_result_sessions "S1 list-arch-true"
    (list_sessions store ~archived:true ());
  print_result_sessions "S1 list-limit2" (list_sessions store ~limit:2 ());
  print_result_sessions "S1 list-limit0" (list_sessions store ~limit:0 ());
  print_result_sessions "S1 list-limit-neg" (list_sessions store ~limit:(-1) ());
  (* cache list merge + subpath post-filter *)
  M.update_session "s1.db" child_id (fun row ->
      { row with Sqlite_store.spath = Some "sub1" });
  Session_store.forget store.sessions child_id;
  let cache_list label ?order ?parent ?search ?directory ?project_id ?subpath
      ?archived ?limit () =
    let rows =
      Session_store.list store.sessions ?order ?parent ?search ?directory
        ?project_id ?subpath ?archived ?limit ()
    in
    Printf.printf "%s ok [%s]\n" label
      (join (List.map (fun s -> s.Session.id) rows))
  in
  cache_list "S1 cache-list" ();
  cache_list "S1 cache-list-subpath" ~subpath:"sub1" ();
  cache_list "S1 cache-list-subpath-none" ~subpath:"nope" ();
  cache_list "S1 cache-list-limit1" ~limit:1 ();
  cache_list "S1 cache-list-limit0" ~limit:0 ();
  Message.set_now 400L;
  let draft2 = Session.create ~title:"CacheOnly" "draft2" in
  ignore (Session_store.put store.sessions draft2);
  cache_list "S1 cache-list-draft" ();
  print_result_sessions "S1 list-draft-absent" (list_sessions store ());
  (* sync semantics *)
  M.update_session "s1.db" "mine" (fun row ->
      { row with Sqlite_store.stitle = Some "Renamed" });
  print_result_unit "S1 sync1" (sync store);
  print_cache "S1" store;
  print_result_opt_session "S1 get-renamed" (get_session store "mine");
  print_result_opt_session "S1 get-child" (get_session store child_id);
  M.delete_session "s1.db" child_id;
  print_result_unit "S1 sync2" (sync store);
  print_result_opt_session "S1 get-child-kept" (get_session store child_id);
  print_result_unit "S1 remove-child" (remove_session store child_id);
  print_result_opt_session "S1 get-child-gone" (get_session store child_id);
  print_result_unit "S1 remove-mine" (remove_session store "mine");
  print_result_opt_session "S1 get-mine-gone" (get_session store "mine");
  print_result_unit "S1 remove-mine-again" (remove_session store "mine");
  (* backend remove failure resurrects *)
  Message.set_now 500L;
  print_result_session "S1 create-victim"
    (create_session store ~id:"victim" ());
  print_result_session "S1 create-victim-kid"
    (create_session store ~id:"victim-kid" ~parentID:"victim" ());
  M.set_fail_tags "s1.db" [ "remove_session" ];
  print_result_unit "S1 remove-victim-fail" (remove_session store "victim");
  print_result_opt_session "S1 get-victim-back" (get_session store "victim");
  M.set_fail_tags "s1.db" [];
  print_result_unit "S1 remove-victim" (remove_session store "victim");
  print_result_opt_session "S1 get-victim-gone" (get_session store "victim");
  print_result_opt_session "S1 get-kid-gone" (get_session store "victim-kid");
  (* append to unloaded session *)
  Message.set_now 600L;
  print_result_session "S1 create-cold" (create_session store ~id:"cold" ());
  Session_store.forget store.sessions "cold";
  append "S1 append-cold" "cold" (msg "c1" "user");
  print_cache "S1C" store;
  print_result_opt_session "S1 get-cold" (get_session store "cold");
  let owner label mid =
    match Session_store.find_message_owner store.sessions mid with
    | Some (sid, m) -> Printf.printf "%s owner %s:%s\n" label sid (Message.id m)
    | None -> Printf.printf "%s owner none\n" label
  in
  owner "S1 owner-c1-cached" "c1";
  Session_store.forget store.sessions "cold";
  owner "S1 owner-c1-backend" "c1";
  owner "S1 owner-u1" "u1";
  owner "S1 owner-zzz" "zzz";
  (* instruction entries *)
  let print_instr label result =
    match result with
    | Ok entries ->
        Printf.printf "%s ok [%s]\n" label
          (join
             (List.map
                (fun (key, json) -> key ^ "=" ^ Json.to_string json)
                entries))
    | Error error -> print_err label error
  in
  print_result_unit "S1 instr-put1"
    (instruction_entry_put store "cold" "k1" (Some (Json.String "v1")));
  print_result_unit "S1 instr-put2"
    (instruction_entry_put store "cold" "k2"
       (Some (Json.Object [ ("a", Json.Number "1") ])));
  print_instr "S1 instr-list" (instruction_entries store "cold");
  print_result_unit "S1 instr-remove"
    (instruction_entry_put store "cold" "k1" None);
  print_instr "S1 instr-list2" (instruction_entries store "cold");
  print_result_unit "S1 instr-overwrite"
    (instruction_entry_put store "cold" "k2" (Some (Json.Number "42")));
  print_instr "S1 instr-list3" (instruction_entries store "cold");
  print_instr "S1 instr-ghost" (instruction_entries store "ghost");
  print_result_unit "S1 instr-put-ghost"
    (instruction_entry_put store "ghost" "k" (Some Json.Null));
  print_instr "S1 instr-ghost2" (instruction_entries store "ghost");
  (* error propagation through sync / get *)
  M.set_fail_tags "s1.db" [ "list_sessions" ];
  print_result_unit "S1 sync-fail" (sync store);
  print_cred_cache "S1F" store;
  M.set_fail_tags "s1.db" [ "get_session" ];
  Session_store.forget store.sessions "cold";
  print_result_opt_session "S1 get-cold-fail" (get_session store "cold");
  M.set_fail_tags "s1.db" [];
  print_result_opt_session "S1 get-cold-ok" (get_session store "cold");
  print_disk "S1" "s1.db";
  close store;
  (* ensure_project across locations *)
  let loc_b = default_location "/work/b" in
  let store = print_open "S1P" (open_file ~location:loc_b "s1.db") in
  Message.set_now 700L;
  print_result_session "S1P create" (create_session store ~id:"pb1" ());
  print_disk "S1P" "s1.db";
  close store;
  let loc_b2 =
    {
      Sqlite_store.project_id = "global:/work/b";
      directory = "/work/b2";
      slug = "b2";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  let store = print_open "S1Q" (open_file ~location:loc_b2 "s1.db") in
  Message.set_now 800L;
  print_result_session "S1Q create" (create_session store ~id:"pb2" ());
  print_disk "S1Q" "s1.db";
  close store

(* --- S2: hydrate eviction --- *)

let eviction_scenarios () =
  let module M = Sqlite_store.Mirror in
  M.set_file_state "s2.db" Sqlite_store.Absent;
  let store = print_open "S2" (open_file ~location:loc_a "s2.db") in
  Session_store.set_cache_limits store.sessions ~max_hydrated:3
    ~max_hydrated_bytes:100000000;
  let create id clock =
    Message.set_now clock;
    print_result_session ("S2 create-" ^ id) (create_session store ~id ())
  in
  let state id =
    match Session_store.entry_state store.sessions id with
    | Some (persisted, evicted) ->
        Printf.printf "S2 state %s persisted=%s evicted=%s\n" id
          (bool_str persisted) (bool_str evicted)
    | None -> Printf.printf "S2 state %s missing\n" id
  in
  let mutate id title =
    match Session_store.cached store.sessions id with
    | Some session -> session.Session.title <- Some title
    | None -> failwith ("not cached: " ^ id)
  in
  create "ea" 1001L;
  create "eb" 1002L;
  create "ec" 1003L;
  mutate "ea" "MutA";
  create "ed" 1004L;
  state "eb";
  create "ee" 1005L;
  state "ec";
  create "ef" 1006L;
  state "ea";
  print_result_sessions "S2 search-muta" (list_sessions store ~search:"muta" ());
  print_result_opt_session "S2 get-ea" (get_session store "ea");
  (match append_message store "eb" (msg "ebm1" "user") with
   | Ok seq -> Printf.printf "S2 append-eb ok seq=%d\n" seq
   | Error error -> print_err "S2 append-eb" error);
  print_result_opt_session "S2 get-eb" (get_session store "eb");
  state "ed";
  mutate "ef" "DirtyF";
  M.set_fail_tags "s2.db" [ "save_session" ];
  create "eg" 1007L;
  create "eh" 1008L;
  create "ei" 1009L;
  state "ef";
  state "eg";
  print_result_sessions "S2 search-dirtyf"
    (list_sessions store ~search:"dirtyf" ());
  M.set_fail_tags "s2.db" [];
  print_result_opt_session "S2 get-eh" (get_session store "eh");
  print_result_opt_session "S2 get-ei" (get_session store "ei");
  create "ej" 1010L;
  state "ef";
  print_result_sessions "S2 search-dirtyf2"
    (list_sessions store ~search:"dirtyf" ());
  print_cache "S2" store;
  close store

(* --- S3: closed-store semantics --- *)

let closed_scenarios () =
  let module M = Sqlite_store.Mirror in
  M.set_file_state "s3.db" Sqlite_store.Absent;
  Message.set_now 3000L;
  let store = print_open "S3" (open_file ~location:loc_a "s3.db") in
  print_result_session "S3 create" (create_session store ~id:"cs1" ());
  print_result_cred "S3 cred-create"
    (credential_create store ~integration_id:"openai" (key_value "k1"));
  close store;
  close store;
  Printf.printf "S3 closed path=%s memory=%s\n" (path store)
    (bool_str (is_memory store));
  print_status "S3" (migration_status store);
  print_result_opt_session "S3 get" (get_session store "cs1");
  print_result_session "S3 create2" (create_session store ~id:"cs2" ());
  print_result_sessions "S3 list" (list_sessions store ());
  (match append_message store "cs1" (msg "x1" "user") with
   | Ok seq -> Printf.printf "S3 append ok seq=%d\n" seq
   | Error error -> print_err "S3 append" error);
  print_result_unit "S3 remove" (remove_session store "cs1");
  print_result_creds "S3 cred-all" (credential_all store);
  print_result_unit "S3 sync" (sync store);
  set_media_blob store ~enabled:true ~blob_dir:(Some "/blobs");
  Printf.printf "S3 media enabled=%s dir=%s\n"
    (bool_str (db store).Sqlite_store.media_blob)
    (opt_str (db store).Sqlite_store.blob_dir);
  (match Session_store.get store.sessions "cs1" with
   | Some session -> Printf.printf "S3 cache-get some %s\n" (session_summary session)
   | None -> Printf.printf "S3 cache-get none\n");
  (match Session_store.get_metadata store.sessions "nope" with
   | Some session -> Printf.printf "S3 cache-meta some %s\n" session.Session.id
   | None -> Printf.printf "S3 cache-meta none\n");
  let rows = Session_store.list store.sessions () in
  Printf.printf "S3 cache-list [%s]\n"
    (join (List.map (fun s -> s.Session.id) rows));
  print_result_unit "S3 refresh" (refresh_credentials store);
  print_cred_cache "S3" store;
  (* memory store close: refresh cannot respawn *)
  let store = print_open "S3M" (open_store ~location:loc_a ":memory:") in
  print_result_session "S3M create" (create_session store ~id:"ms1" ());
  close store;
  print_result_unit "S3M refresh" (refresh_credentials store);
  print_result_creds "S3M cred-all" (credential_all store)

(* --- S4: reopen persistence --- *)

let persistence_scenarios () =
  let module M = Sqlite_store.Mirror in
  M.set_file_state "s4.db" Sqlite_store.Absent;
  Message.set_now 4000L;
  let store = print_open "S4" (open_file ~location:loc_a "s4.db") in
  print_result_session "S4 parent"
    (create_session store ~id:"par" ~title:"Parent" ());
  Message.set_now 4001L;
  print_result_session "S4 child"
    (create_session store ~id:"kid" ~parentID:"par" ());
  (match append_message store "par" (msg "pm1" "user") with
   | Ok seq -> Printf.printf "S4 append ok seq=%d\n" seq
   | Error error -> print_err "S4 append" error);
  print_result_cred "S4 cred"
    (credential_create store ~integration_id:"openai" (key_value "kk"));
  close store;
  Message.set_now 4002L;
  let store = print_open "S4R" (open_file ~location:loc_a "s4.db") in
  print_cache "S4R" store;
  print_result_opt_session "S4R get-par" (get_session store "par");
  print_result_sessions "S4R children" (children store "par");
  print_cred_cache "S4R" store;
  close store

(* --- C: credential adapter --- *)

let credential_scenarios () =
  let module M = Sqlite_store.Mirror in
  M.set_file_state "c1.db" Sqlite_store.Absent;
  Message.set_now 5000L;
  let store = print_open "C1" (open_file ~location:loc_a "c1.db") in
  print_result_cred "C1 create1"
    (credential_create store ~integration_id:"openai" (key_value "k1"));
  Message.set_now 5001L;
  print_result_cred "C1 create2"
    (credential_create store ~integration_id:"openai" ~activate:false
       (key_value "k2"));
  Message.set_now 5002L;
  print_result_cred "C1 create3"
    (credential_create store ~integration_id:"anthropic" ~activate:false
       (key_value "k3"));
  let first_id =
    match credential_all store with
    | Ok (entry :: _) -> entry.Credential.id
    | _ -> failwith "no creds"
  in
  print_result_cred "C1 create-dup"
    (credential_create store ~id:first_id ~integration_id:"openai"
       (key_value "kx"));
  print_result_creds "C1 all" (credential_all store);
  print_result_creds "C1 list-openai" (credential_list store "openai");
  print_result_opt_cred "C1 active-openai" (credential_active store "openai");
  print_result_opt_cred "C1 get-ghost" (credential_get store "ghost");
  let second_id =
    match credential_list store "openai" with
    | Ok entries ->
        (List.find (fun e -> not e.Credential.active) entries).Credential.id
    | _ -> failwith "no inactive"
  in
  print_result_bool "C1 activate2" (credential_activate store second_id);
  print_result_opt_cred "C1 active2" (credential_active store "openai");
  print_result_bool "C1 activate2-again" (credential_activate store second_id);
  print_result_bool "C1 activate-ghost" (credential_activate store "ghost");
  print_cred_cache "C1" store;
  print_result_bool "C1 update-label"
    (credential_update store first_id ~label:"Main" ());
  print_result_bool "C1 update-label-same"
    (credential_update store first_id ~label:"Main" ());
  print_result_bool "C1 update-ghost"
    (credential_update store "ghost" ~label:"X" ());
  print_result_bool "C1 update-value"
    (credential_update store second_id ~value:(key_value "k2b") ());
  print_result_creds "C1 all2" (credential_all store);
  print_result_bool "C1 remove-active" (credential_remove store second_id);
  print_result_opt_cred "C1 active3" (credential_active store "openai");
  print_result_bool "C1 remove-first" (credential_remove store first_id);
  print_result_opt_cred "C1 active4" (credential_active store "openai");
  print_result_bool "C1 remove-ghost" (credential_remove store "ghost");
  print_cred_cache "C1B" store;
  close store;
  (* legacy NULL-active + NULL-integration rows *)
  M.add_cred "c1.db" ~id:"legacy1" ~integration:(Some "old") ~label:"Legacy"
    ~value:"{\"type\":\"key\",\"key\":\"lk\"}" ~active:None ~created:50L;
  M.add_cred "c1.db" ~id:"nullint" ~integration:None ~label:"Null"
    ~value:"{\"type\":\"key\",\"key\":\"nk\"}" ~active:None ~created:51L;
  let store = print_open "C2" (open_file ~location:loc_a "c1.db") in
  print_result_creds "C2 all" (credential_all store);
  print_result_opt_cred "C2 active-old" (credential_active store "old");
  print_result_opt_cred "C2 get-nullint" (credential_get store "nullint");
  Message.set_now 5010L;
  print_result_cred "C2 create-old-inactive"
    (credential_create store ~integration_id:"old" ~activate:false
       (key_value "newk"));
  print_result_opt_cred "C2 active-old2" (credential_active store "old");
  print_disk "C2" "c1.db";
  print_result_bool "C2 remove-nullint" (credential_remove store "nullint");
  print_result_bool "C2 remove-nullint2" (credential_remove store "nullint");
  print_cred_cache "C2" store;
  close store;
  (* bad stored values *)
  let bad_case label value =
    let store = expect_open "C3" (open_file ~location:loc_a "c1.db") in
    M.add_cred "c1.db" ~id:("bad" ^ label) ~integration:(Some "bad")
      ~label:"Bad" ~value ~active:(Some 0) ~created:60L;
    print_result_creds ("C3 bad" ^ label) (credential_all store);
    close store;
    (* drop the bad row again for the next case *)
    let disk = M.disk "c1.db" in
    disk.Sqlite_store.dcreds :=
      List.filter
        (fun row -> row.Sqlite_store.cid <> "bad" ^ label)
        !(disk.Sqlite_store.dcreds)
  in
  (* open itself must fail while a bad row is present *)
  M.add_cred "c1.db" ~id:"badopen" ~integration:(Some "bad") ~label:"Bad"
    ~value:"{oops" ~active:(Some 0) ~created:59L;
  (match open_file ~location:loc_a "c1.db" with
   | Ok _ -> Printf.printf "C3 open-bad ok unexpected\n"
   | Error error -> print_err "C3 open-bad" error);
  let disk = M.disk "c1.db" in
  disk.Sqlite_store.dcreds :=
    List.filter (fun row -> row.Sqlite_store.cid <> "badopen") !(disk.Sqlite_store.dcreds);
  bad_case "1" "{oops";
  bad_case "2" "{\"type\":\"weird\"}";
  bad_case "3"
    "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":-1}";
  bad_case "4" "{\"type\":\"key\"}";
  bad_case "5" "{\"type\":\"key\",\"key\":5}";
  bad_case "6" "[]";
  bad_case "7" "{\"type\":\"key\",\"key\":\"k\",\"metadata\":5}";
  bad_case "8" "{\"type\":\"key\",\"key\":\"k\",\"configuration\":5}";
  bad_case "9" "{\"key\":\"k\"}";
  bad_case "10" "{\"type\":5,\"key\":\"k\"}";
  (* configuration merge decode *)
  M.add_cred "c1.db" ~id:"cfg1" ~integration:(Some "cfg") ~label:"Cfg"
    ~value:
      "{\"type\":\"key\",\"key\":\"k\",\"metadata\":{\"a\":\"1\",\"b\":\"2\"},\"configuration\":{\"b\":\"9\",\"c\":\"3\"}}"
    ~active:(Some 1) ~created:70L;
  let store = print_open "C4" (open_file ~location:loc_a "c1.db") in
  print_result_opt_cred "C4 get-cfg" (credential_get store "cfg1");
  close store;
  let disk = M.disk "c1.db" in
  disk.Sqlite_store.dcreds :=
    List.filter (fun row -> row.Sqlite_store.cid <> "cfg1") !(disk.Sqlite_store.dcreds);
  (* two bad rows: fold order decides the reported error *)
  M.add_cred "c1.db" ~id:"badA" ~integration:(Some "bad") ~label:"Bad"
    ~value:"{\"type\":\"weird\"}" ~active:(Some 0) ~created:80L;
  M.add_cred "c1.db" ~id:"badB" ~integration:(Some "bad") ~label:"Bad"
    ~value:"{\"type\":\"key\"}" ~active:(Some 0) ~created:81L;
  (match open_file ~location:loc_a "c1.db" with
   | Ok _ -> Printf.printf "C5 open ok unexpected\n"
   | Error error -> print_err "C5" error);
  let disk = M.disk "c1.db" in
  disk.Sqlite_store.dcreds :=
    List.filter
      (fun row -> row.Sqlite_store.cid <> "badA" && row.Sqlite_store.cid <> "badB")
      !(disk.Sqlite_store.dcreds);
  (* refresh failure after a landed create *)
  let store = print_open "C6" (open_file ~location:loc_a "c1.db") in
  M.set_fail_tags "c1.db" [ "credential_all" ];
  print_result_cred "C6 create-refresh-fail"
    (credential_create store ~integration_id:"openai" (key_value "kr"));
  M.set_fail_tags "c1.db" [];
  print_result_creds "C6 all" (credential_all store);
  print_cred_cache "C6" store;
  close store

let () =
  Message.set_now 1000L;
  pure ();
  probe_scenarios ();
  open_scenarios ();
  legacy_scenarios ();
  session_scenarios ();
  eviction_scenarios ();
  closed_scenarios ();
  persistence_scenarios ();
  credential_scenarios ();
  Printf.printf "DONE\n"
