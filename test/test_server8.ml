open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let get_ok = function Ok value -> value | Error _ -> failwith "expected Ok"

let () =
  (* --- openapi full schema document --- *)
  (match Openapi.document_text () with
   | None -> failwith "openapi document missing (gzip?)"
   | Some text ->
       assert_true "openapi length"
         (String.length text = Openapi_snapshot.raw_length);
       (match Json.parse text with
        | Ok doc ->
            assert_true "openapi version"
              (Json.find "openapi" doc = Some (Json.String "3.1.0"));
            let paths =
              match Json.find "paths" doc with
              | Some (Json.Object paths) -> paths
              | _ -> []
            in
            assert_true "openapi paths" (List.length paths >= 170);
            let schemas =
              match Json.find "components" doc with
              | Some components -> (
                  match Json.find "schemas" components with
                  | Some (Json.Object schemas) -> schemas
                  | _ -> [])
              | None -> []
            in
            assert_true "openapi schemas" (List.length schemas >= 600);
            assert_true "openapi security" (Json.find "security" doc <> None);
            assert_true "openapi tags" (Json.find "tags" doc <> None)
        | Error _ -> failwith "openapi parse"));
  let response =
    Http_server.handle
      ~handler:(fun _ _ _ -> None)
      {
        Http_server.method_ = "GET";
        path = "/openapi.json";
        query = [];
        headers = [];
        body = "";
      }
  in
  assert_true "openapi status" (response.Http_server.status = 200);
  assert_true "openapi full body"
    (String.length response.Http_server.body > 500000);
  assert_true "openapi schema ref"
    (contains response.Http_server.body "#/components/schemas/");

  (* --- asset catch-up diff --- *)
  let dir = Filename.temp_file "server8" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let png = Filename.concat dir "pic.png" in
  let channel = open_out_bin png in
  output_string channel "png-bytes";
  close_out channel;
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  get_ok
    (Sqlite_store.upsert_project store ~id:"proj8" ~worktree:dir ());
  let location =
    {
      Sqlite_store.project_id = "proj8";
      directory = dir;
      slug = "s8";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  let session =
    get_ok (Sqlite_store.create_session store ~title:"a" ~location ())
  in
  let session_id = Session.id session in
  (* Message written before the index existed: insert directly,
     bypassing append_message's write-time indexing. *)
  let message =
    Message.synthetic
      ~metadata:
        [
          ("source", Message.String "generate_image");
          ("state", Message.String "completed");
        ]
      ("Image request finished. Saved image: " ^ png ^ " (test/image).")
  in
  ignore
    (get_ok
       (Sqlite_store.exec store
          (Printf.sprintf
             "INSERT INTO session_message (id, session_id, type, seq, \
              time_created, time_updated, data) VALUES ('%s', '%s', \
              'synthetic', 0, 1, 1, '%s');"
             (Message.id message) session_id
             (String.concat "''"
                (String.split_on_char '\''
                   (Message_json.json_to_string (Message_json.to_json message)))))));
  assert_true "no rows before catch-up"
    (get_ok (Sqlite_store.list_session_assets store session_id) = []);
  let diff = get_ok (Sqlite_store.catch_up_session_assets store session_id) in
  assert_true "catch-up added" (List.length diff.Sqlite_store.added = 1);
  assert_true "catch-up no removed" (diff.Sqlite_store.removed = []);
  let rows = get_ok (Sqlite_store.list_session_assets store session_id) in
  assert_true "rows after catch-up" (List.length rows = 1);
  (* Second catch-up is a no-op diff. *)
  let diff2 = get_ok (Sqlite_store.catch_up_session_assets store session_id) in
  assert_true "catch-up idempotent"
    (diff2.Sqlite_store.added = [] && diff2.Sqlite_store.updated = []
    && diff2.Sqlite_store.removed = []);
  (* Stale row for a deleted message is removed by catch-up. *)
  ignore
    (get_ok
       (Sqlite_store.exec store
          (Printf.sprintf
             "INSERT INTO session_asset (id, session_id, message_id, seq, \
              position, source, type, mime, key, time_created, \
              time_updated) VALUES ('stale:0', '%s', 'msg_gone', 9, 0, \
              'user', 'image', 'image/png', 'file:local:/gone.png', 1, 1);"
             session_id)));
  let diff3 = get_ok (Sqlite_store.catch_up_session_assets store session_id) in
  assert_true "catch-up removed stale"
    (List.length diff3.Sqlite_store.removed = 1);
  Sqlite_store.close store;

  (* --- per-directory automations config --- *)
  let state = Server_gap.make_state () in
  Server_gap.set_automation_directory_config state (fun directory ->
      if directory = "/off" then Some false
      else if directory = "/on" then Some true
      else None);
  assert_true "dir off" (not (Server_gap.automations_enabled_for state "/off"));
  assert_true "dir on" (Server_gap.automations_enabled_for state "/on");
  assert_true "dir fallback flag"
    (Server_gap.automations_enabled_for state "/other"
    = Server_gap.flag_enabled state "automations");
  print_endline "test_server8 ok"
