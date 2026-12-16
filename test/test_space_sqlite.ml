(* Space + machine SQLite persistence: rows/epoch/floor in the
   [space] table, machine rows in [machine], invitations in kv
   under machine.invite:<id>, all surviving a restart (fresh state
   attached to the same database file). *)

open Ocaml_opencode_lib

let assert_true name value =
  if not value then failwith ("assert failed: " ^ name)

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let temp_db () =
  let path = Filename.temp_file "space-sqlite-" ".db" in
  Unix.unlink path;
  path

let open_db path =
  match Sqlite_store.open_store path with
  | Ok db -> db
  | Error error -> failwith (Sqlite_store.error_to_string error)

let query_one db columns rest =
  match Sqlite_store.query_one db columns rest with
  | Ok row -> row
  | Error error -> failwith (Sqlite_store.error_to_string error)

let change space key value = { Server_media.space; key; value }

let () =
  Random.self_init ();
  let path = temp_db () in
  let db = open_db path in

  (* --- space write-through + restart reload --- *)
  let media = Server_media.make_state () in
  Server_media.attach_db media db;
  let heads =
    Server_media.space_write media.space
      [
        change "alpha" "a" (Some "1");
        change "alpha" "b" (Some "2");
        change "beta" "x" (Some "9");
        change "alpha" "a" None;
      ]
  in
  assert_eq "alpha head" "3"
    (string_of_int (List.assoc "alpha" (List.map (fun (s, r, _) -> (s, r)) heads)));
  let epoch = media.space.epoch in
  assert_true "epoch row stored"
    (query_one db [ "value" ]
       "FROM space WHERE space = '' AND key = 'epoch'"
     = Some [ Some epoch ]);
  assert_true "tombstone row stored"
    (query_one db [ "value"; "revision" ]
       "FROM space WHERE space = 'alpha' AND key = 'a'"
     = Some [ None; Some "3" ]);
  Sqlite_store.close db;

  (* Restart: fresh state, same file. Epoch, rows, tombstone and
     head survive; the next revision is never reissued. *)
  let db = open_db path in
  let media2 = Server_media.make_state () in
  assert_true "fresh epoch differs" (media2.space.epoch <> epoch);
  Server_media.attach_db media2 db;
  assert_eq "epoch kept" epoch media2.space.epoch;
  assert_eq "alpha head kept" "3"
    (string_of_int (Server_media.space_head media2.space "alpha"));
  let pages =
    Server_media.space_sync media2.space
      [ ("alpha", Some (epoch ^ ".1")); ("beta", None) ]
  in
  (match pages with
   | [ delta; snapshot ] ->
       assert_eq "delta type" "\"delta\""
         (Json.to_string (Option.get (Json.find "type" delta)));
       assert_eq "delta deleted" "[\"a\"]"
         (Json.to_string (Option.get (Json.find "deleted" delta)));
       assert_eq "snapshot entries" "[{\"key\":\"x\",\"value\":\"9\"}]"
         (Json.to_string (Option.get (Json.find "entries" snapshot)))
   | _ -> failwith "sync pages");
  let heads =
    Server_media.space_write media2.space [ change "alpha" "c" (Some "3") ]
  in
  assert_eq "revision continues" "4"
    (string_of_int (List.assoc "alpha" (List.map (fun (s, r, _) -> (s, r)) heads)));

  (* resetEpoch persists *)
  Server_media.space_reset media2.space;
  let epoch2 = media2.space.epoch in
  assert_true "epoch replaced" (epoch2 <> epoch);
  Sqlite_store.close db;
  let db = open_db path in
  let media3 = Server_media.make_state () in
  Server_media.attach_db media3 db;
  assert_eq "reset epoch kept" epoch2 media3.space.epoch;

  (* floor meta row: purge writes it, attach reloads it *)
  ignore
    (Sqlite_store.exec db
       "INSERT INTO space (space, key, value, revision) VALUES \
        ('', 'floor:gamma', '41', 0) ON CONFLICT(space, key) DO UPDATE \
        SET value = excluded.value;");
  let media4 = Server_media.make_state () in
  Server_media.attach_db media4 db;
  assert_eq "floor kept" "41"
    (string_of_int (Server_media.space_floor media4.space "gamma"));

  (* --- machine registry + invitation persistence --- *)
  let home = Option.get (Machine_link.identity_generate ()) in
  let registry = Machine_link.make_registry home in
  Machine_link.attach_db registry db;
  let reach =
    [
      Json.Object
        [
          ("type", Json.String "url");
          ("url", Json.String "ws://127.0.0.1:4096/api/experimental/machine/link");
        ];
    ]
  in
  let join, _expires =
    match Machine_link.invite registry ~name:"gpu" ~reach ~replace:false with
    | Ok value -> value
    | Error _ -> failwith "invite"
  in
  let decoded = Option.get (Machine_link.Join.decode join) in
  assert_true "machine row stored unpaired"
    (query_one db [ "key" ] "FROM machine WHERE id = 'gpu'"
     = Some [ None ]);
  (match
     query_one db [ "value" ] "FROM kv WHERE key = 'machine.invite:gpu'"
   with
   | Some [ Some value ] -> (
       match Json.parse value with
       | Ok json ->
           assert_eq "invitation hash only"
             (Machine_link.secret_digest decoded.secret)
             (match Json.find "hash" json with
              | Some (Json.String hash) -> hash
              | _ -> failwith "hash field");
           assert_true "secret not stored"
             (not (String.equal value (Machine_link.base64url_encode decoded.secret)))
       | Error _ -> failwith "invitation json")
   | _ -> failwith "invitation row");
  Sqlite_store.close db;

  (* Restart before the worker arrives: invitation still honoured. *)
  let db = open_db path in
  let registry2 = Machine_link.make_registry home in
  Machine_link.attach_db registry2 db;
  assert_true "known after restart" (Machine_link.known registry2 "gpu");
  assert_true "unpaired after restart"
    (not (Machine_link.is_paired registry2 "gpu"));
  let worker_key = String.make 32 'w' in
  (* Malformed key does not spend the secret. *)
  assert_true "short key refused"
    (Machine_link.join registry2 ~secret:decoded.secret ~key:"short" = None);
  assert_eq "join after restart" "gpu"
    (Option.get (Machine_link.join registry2 ~secret:decoded.secret ~key:worker_key));
  assert_true "invitation spent"
    (query_one db [ "value" ] "FROM kv WHERE key = 'machine.invite:gpu'"
     = None);
  assert_true "key stored base64url"
    (query_one db [ "key" ] "FROM machine WHERE id = 'gpu'"
     = Some [ Some (Machine_link.base64url_encode worker_key) ]);
  (* Single use: the same secret never pairs again. *)
  assert_true "secret single use"
    (Machine_link.join registry2 ~secret:decoded.secret
       ~key:(String.make 32 'x')
     = None);
  Sqlite_store.close db;

  (* Restart paired: identify answers from the stored key. *)
  let db = open_db path in
  let registry3 = Machine_link.make_registry home in
  Machine_link.attach_db registry3 db;
  assert_true "paired after restart" (Machine_link.is_paired registry3 "gpu");
  assert_eq "identify after restart" "gpu"
    (Option.get (Machine_link.identify registry3 worker_key));

  (* Already paired without replace: invite refused, and a join
     against a replace=false invitation for a paired machine is
     spent but does not re-pair. *)
  assert_true "invite paired refused"
    (match Machine_link.invite registry3 ~name:"gpu" ~reach ~replace:false with
     | Error (Machine_link.Already_paired _) -> true
     | _ -> false);
  let join2, _ =
    match Machine_link.invite registry3 ~name:"gpu" ~reach ~replace:true with
    | Ok value -> value
    | Error _ -> failwith "replace invite"
  in
  let decoded2 = Option.get (Machine_link.Join.decode join2) in
  let worker_key2 = String.make 32 'y' in
  assert_eq "replace join" "gpu"
    (Option.get
       (Machine_link.join registry3 ~secret:decoded2.secret ~key:worker_key2));
  assert_true "old key forgotten"
    (Machine_link.identify registry3 worker_key = None);

  (* Duplicate key on another machine is refused and spent. *)
  let join3, _ =
    match Machine_link.invite registry3 ~name:"box" ~reach ~replace:false with
    | Ok value -> value
    | Error _ -> failwith "box invite"
  in
  let decoded3 = Option.get (Machine_link.Join.decode join3) in
  assert_true "duplicate key refused"
    (Machine_link.join registry3 ~secret:decoded3.secret ~key:worker_key2
     = None);
  assert_true "box still unpaired" (not (Machine_link.is_paired registry3 "box"));

  (* Remove forgets row + invitation durably. *)
  let _join4, _ =
    match Machine_link.invite registry3 ~name:"box" ~reach ~replace:false with
    | Ok value -> value
    | Error _ -> failwith "box re-invite"
  in
  assert_true "remove box" (Machine_link.remove registry3 "box");
  assert_true "machine row gone"
    (query_one db [ "id" ] "FROM machine WHERE id = 'box'" = None);
  assert_true "invitation gone"
    (query_one db [ "value" ] "FROM kv WHERE key = 'machine.invite:box'"
     = None);
  Sqlite_store.close db;
  let db = open_db path in
  let registry4 = Machine_link.make_registry home in
  Machine_link.attach_db registry4 db;
  assert_true "box forgotten after restart"
    (not (Machine_link.known registry4 "box"));
  assert_true "gpu kept after restart" (Machine_link.known registry4 "gpu");
  Sqlite_store.close db;
  (try Unix.unlink path with Unix.Unix_error _ -> ());
  (try Unix.unlink (path ^ "-wal") with Unix.Unix_error _ -> ());
  (try Unix.unlink (path ^ "-shm") with Unix.Unix_error _ -> ());
  print_endline "test_space_sqlite ok"
