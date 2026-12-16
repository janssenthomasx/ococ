open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let temp_db () =
  let path =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lion-session-model-%d.db" (Unix.getpid ()))
  in
  List.iter
    (fun suffix ->
      let file = path ^ suffix in
      if Sys.file_exists file then Sys.remove file)
    [ ""; "-wal"; "-shm" ];
  path

let () =
  (* Session.Info full fields + JSON shape *)
  let session =
    Session.create ~projectID:"proj_1" ~agent:"build"
      ~location:{ Session.directory = "/tmp/proj/sub"; workspaceID = Some "ws_1" }
      ~subpath:"sub" ~cost:1.5
      ~tokens:
        {
          Session.input = 10;
          output = 20;
          reasoning = 3;
          cache_read = 4;
          cache_write = 5;
        }
      ~outcome:"succeeded" ~title:"hello"
      ~metadata:[ ("k", Json.String "v") ]
      "ses_model1"
  in
  let info = Session.info_json session in
  assert_eq "projectID" "proj_1"
    (match Json.find "projectID" info with
     | Some (Json.String v) -> v
     | _ -> "?");
  assert_eq "location directory" "/tmp/proj/sub"
    (match Json.find "location" info with
     | Some loc -> (
         match Json.find "directory" loc with
         | Some (Json.String v) -> v
         | _ -> "?")
     | None -> "?");
  assert (Json.find "subpath" info = Some (Json.String "sub"));
  assert (Json.find "cost" info = Some (Json.Number "1.5"));
  assert (Json.find "outcome" info = Some (Json.String "succeeded"));

  (* store filters + child inheritance *)
  let store = Session_store.create_store () in
  let parent =
    match
      Session_store.create store ~id:"ses_parent" ~projectID:"proj_1"
        ~location:{ Session.directory = "/tmp/proj"; workspaceID = None }
        ~metadata:[ ("a", Json.Number "1") ] ()
    with
    | Ok s -> s
    | Error _ -> failwith "parent create"
  in
  ignore parent;
  let child =
    match
      Session_store.create store ~id:"ses_child" ~parentID:"ses_parent" ()
    with
    | Ok s -> s
    | Error _ -> failwith "child create"
  in
  assert_eq "child inherits project" "proj_1" child.Session.projectID;
  assert_eq "child inherits directory" "/tmp/proj"
    child.Session.location.directory;
  assert (child.Session.metadata = Some [ ("a", Json.Number "1") ]);
  assert (
    List.length
      (Session_store.list store ~directory:"/tmp/proj" ~limit:10 ())
    = 2);
  assert (
    Session_store.list store ~project_id:"other" ~limit:10 () = []);
  assert (
    List.length (Session_store.list store ~archived:false ~limit:10 ()) = 2);
  assert (Session_store.list store ~archived:true ~limit:10 () = []);

  (* full schema bootstrap + session round-trip *)
  let path = temp_db () in
  let db =
    match Sqlite_store.open_store path with
    | Ok db -> db
    | Error e -> failwith (Sqlite_store.error_to_string e)
  in
  let tables =
    match
      Sqlite_store.query db [ "name" ]
        "FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%'"
    with
    | Ok rows ->
        List.filter_map (function [ Some n ] -> Some n | _ -> None) rows
    | Error e -> failwith (Sqlite_store.error_to_string e)
  in
  List.iter
    (fun table ->
      if not (List.mem table tables) then
        failwith ("missing table " ^ table))
    Sqlite_store.full_tables;
  assert_eq "full table count" "33"
    (string_of_int (List.length Sqlite_store.full_tables));
  (match
     Sqlite_store.upsert_project db ~id:"proj_1" ~worktree:"/tmp/proj" ()
   with
   | Ok () -> ()
   | Error e -> failwith (Sqlite_store.error_to_string e));
  session.Session.fork <-
    Some
      {
        Session.sessionID = "ses_parent";
        boundary_type = "through";
        boundary_messageID = "msg_1";
      };
  session.Session.revert <-
    Some
      {
        Session.messageID = "msg_2";
        partID = None;
        snapshot = Some "snap_1";
        files = Some [];
      };
  session.Session.permissions <-
    Some (Json.Array [ Json.Object [ ("action", Json.String "read") ] ]);
  session.Session.time_archived <- Some 123456L;
  let location : Sqlite_store.session_location =
    {
      project_id = "proj_1";
      directory = "/tmp/proj/sub";
      slug = "sub";
      version = "2.5.1";
      workspace_id = Some "ws_1";
      path = Some "sub";
    }
  in
  (match Sqlite_store.put_session db ~location session with
   | Ok _ -> ()
   | Error e -> failwith (Sqlite_store.error_to_string e));
  let loaded =
    match Sqlite_store.get_session db "ses_model1" with
    | Ok (Some s) -> s
    | _ -> failwith "get_session"
  in
  assert_eq "loaded project" "proj_1" loaded.Session.projectID;
  assert_eq "loaded directory" "/tmp/proj/sub"
    loaded.Session.location.directory;
  assert (loaded.Session.location.workspaceID = Some "ws_1");
  assert (loaded.Session.subpath = Some "sub");
  assert (loaded.Session.cost = 1.5);
  assert (loaded.Session.tokens.input = 10);
  assert (loaded.Session.tokens.cache_write = 5);
  assert (loaded.Session.outcome = Some "succeeded");
  assert (loaded.Session.time_archived = Some 123456L);
  assert (loaded.Session.metadata = Some [ ("k", Json.String "v") ]);
  (match loaded.Session.fork with
   | Some fork ->
       assert_eq "fork session" "ses_parent" fork.Session.sessionID;
       assert_eq "fork boundary" "through" fork.Session.boundary_type
   | None -> failwith "fork lost");
  (match loaded.Session.revert with
   | Some revert ->
       assert_eq "revert message" "msg_2" revert.Session.messageID;
       assert (revert.Session.snapshot = Some "snap_1")
   | None -> failwith "revert lost");
  assert (loaded.Session.permissions <> None);

  (* session_deep persistence: inbox + move + revert across attach *)
  let mem = Session_store.create_store () in
  ignore (Session_store.put mem loaded);
  let deep = Session_deep.make_state () in
  Session_deep.attach_db deep db;
  assert (
    Session_deep.location_of deep "ses_model1"
    = Some
        {
          Session_deep.directory = "/tmp/proj/sub";
          workspace_id = Some "ws_1";
          project_id = "proj_1";
          subpath = Some "sub";
        });
  assert (Session_deep.fork_of deep "ses_model1" <> None);
  assert (Session_deep.revert_of deep "ses_model1" <> None);
  let item =
    Session_deep.admit deep ~session_id:"ses_model1" ~id:"msg_inbox1"
      ~kind:"user"
      ~payload:(Json.Object [ ("text", Json.String "hi") ])
      ~delivery:"queue" ~admitted_after:0
  in
  ignore item;
  (match
     Session_deep.change_delivery deep ~session_id:"ses_model1"
       ~inbox_id:"msg_inbox1" ~delivery:"steer"
   with
   | Ok () -> ()
   | Error () -> failwith "change_delivery");
  Session_deep.apply_move deep ~session_id:"ses_model1"
    {
      Session_deep.directory = "/tmp/proj/other";
      workspace_id = None;
      project_id = "proj_1";
      subpath = Some "other";
    };
  Sqlite_store.close db;
  let db2 =
    match Sqlite_store.open_store path with
    | Ok db -> db
    | Error e -> failwith (Sqlite_store.error_to_string e)
  in
  let deep2 = Session_deep.make_state () in
  Session_deep.attach_db deep2 db2;
  let inbox = Session_deep.inbox_list deep2 "ses_model1" in
  assert_eq "inbox persisted" "1" (string_of_int (List.length inbox));
  assert_eq "inbox delivery persisted" "steer"
    (List.hd inbox).Session_deep.delivery;
  (match Session_deep.location_of deep2 "ses_model1" with
   | Some loc ->
       assert_eq "move persisted" "/tmp/proj/other" loc.directory;
       assert (loc.subpath = Some "other")
   | None -> failwith "location lost");
  Session_deep.cancel_inbox deep2 ~session_id:"ses_model1"
    ~inbox_id:"msg_inbox1";
  let deep3 = Session_deep.make_state () in
  Session_deep.attach_db deep3 db2;
  assert (Session_deep.inbox_list deep3 "ses_model1" = []);
  Sqlite_store.close db2;
  List.iter
    (fun suffix ->
      let file = path ^ suffix in
      if Sys.file_exists file then Sys.remove file)
    [ ""; "-wal"; "-shm" ];
  print_endline "test_session_model ok"
