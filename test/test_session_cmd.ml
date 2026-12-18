open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let get_ok = function Ok v -> v | Error _ -> assert false

let () =
  let store = Session_store.create_store () in
  let older =
    get_ok
      (Session_store.create store ~id:"ses_older" ~title:"First\nsession" ())
  in
  older.Session.time_updated <- 1_700_000_000_000L;
  let newer =
    get_ok (Session_store.create store ~id:"ses_newer" ~title:"Second" ())
  in
  newer.Session.time_updated <- 1_700_000_100_000L;
  let _child =
    get_ok
      (Session_store.create store ~id:"ses_child" ~parentID:"ses_newer"
         ~title:"Child" ())
  in
  (* list table: root only, newest first, title cleaned, tab separated *)
  let table =
    Session_cmd.list store ~project_id:"proj_1" ~directory:"/tmp/proj" ()
  in
  assert (contains table "ses_newer\tSecond\t");
  assert (contains table "ses_older\tFirst session\t");
  assert (not (contains table "ses_child"));
  assert (
    String.length table > 0 && table.[String.length table - 1] = '\n');
  (* list json fields *)
  let json =
    Session_cmd.list store ~project_id:"proj_1" ~directory:"/tmp/proj"
      ~format:Session_cmd.Json ()
  in
  assert (contains json "\"id\": \"ses_newer\"");
  assert (contains json "\"projectId\": \"proj_1\"");
  assert (contains json "\"directory\": \"/tmp/proj\"");
  assert (contains json "\"updated\": 1700000100000");
  (* max-count *)
  let one =
    Session_cmd.list store ~project_id:"p" ~directory:"/d" ~max_count:1 ()
  in
  assert (contains one "ses_newer" && not (contains one "ses_older"));
  (* empty store: table prints nothing, json prints [] *)
  let empty = Session_store.create_store () in
  assert (Session_cmd.list empty ~project_id:"p" ~directory:"/d" () = "");
  assert (
    Session_cmd.list empty ~project_id:"p" ~directory:"/d"
      ~format:Session_cmd.Json ()
    = "[]\n");
  (* untitled *)
  let _untitled =
    get_ok (Session_store.create empty ~id:"ses_untitled" ())
  in
  assert (
    contains
      (Session_cmd.list empty ~project_id:"p" ~directory:"/d" ())
      "Untitled session");
  (* export settled only + sanitize *)
  Session.add_user newer "secret prompt";
  let model = Message.parse_model_ref "anthropic/claude-sonnet-4" in
  let settled =
    Message.Assistant
      {
        base = Message.base ();
        agent = "build";
        model;
        credentialID = None;
        content = [ Message.Text { text = "answer"; native = None } ];
        finish = Some "stop";
        rawFinish = None;
        cost = None;
        tokens = None;
        error = None;
        time_first_token = None;
        time_streamed = None;
        snapshot = None;
        native = None;
        retry = None;
        time_completed = Some (Message.now_ms ());
      }
  in
  ignore (Session.add_message newer settled);
  ignore
    (Session.add_message newer
       (Message.assistant_text ~agent:"build" ~model "streaming"));
  let exported =
    get_ok
      (Session_cmd.export_by_id store ~project_id:"proj_1"
         ~directory:"/tmp/proj" "ses_newer")
  in
  assert (contains exported "\"info\"");
  assert (contains exported "\"messages\"");
  assert (contains exported "secret prompt");
  assert (contains exported "answer");
  assert (not (contains exported "streaming"));
  let sanitized =
    get_ok
      (Session_cmd.export_by_id store ~project_id:"proj_1"
         ~directory:"/tmp/proj" ~sanitize:true "ses_newer")
  in
  assert (not (contains sanitized "secret prompt"));
  assert (contains sanitized "[redacted:text:");
  assert (contains sanitized "[redacted:session-title:ses_newer]");
  assert (contains sanitized "/[redacted:session-directory:ses_newer]");
  (match
     Session_cmd.export_by_id store ~project_id:"p" ~directory:"/d" "ses_nope"
   with
   | Error "Session not found: ses_nope" -> ()
   | _ -> assert false);
  (* import round trip into a fresh store *)
  let store2 = Session_store.create_store () in
  (match get_ok (Session_cmd.import_into store2 exported) with
   | Session_cmd.Imported "ses_newer" -> ()
   | _ -> assert false);
  let imported = Option.get (Session_store.get store2 "ses_newer") in
  assert (imported.Session.title = Some "Second");
  assert (Session.count imported = 2);
  assert (
    Session_cmd.import_output (Session_cmd.Imported "ses_newer")
    = "Imported session: ses_newer\n");
  (* import again: already exists *)
  (match get_ok (Session_cmd.import_into store2 exported) with
   | Session_cmd.Already_exists -> ()
   | _ -> assert false);
  assert (
    Session_cmd.import_output Session_cmd.Already_exists
    = "Session already exists\n");
  (* import with missing parent: info must pass schema validation
     (par14) to reach the parent check *)
  let orphan =
    "{\"info\":{\"id\":\"ses_orphan\",\"parentID\":\"ses_missing\",\"projectID\":\"proj_1\",\"cost\":0,\"tokens\":{\"input\":0,\"output\":0,\"reasoning\":0,\"cache\":{\"read\":0,\"write\":0}},\"time\":{\"created\":1700000000000,\"updated\":1700000000000},\"location\":{\"directory\":\"/tmp/proj\"}},\"messages\":[]}"
  in
  (match Session_cmd.import_into store2 orphan with
   | Error "Session not found: ses_missing" -> ()
   | _ -> assert false);
  (* delete cascades to children *)
  assert (
    get_ok (Session_cmd.delete store "ses_newer")
    = "Session ses_newer deleted\n");
  assert (Session_store.get store "ses_child" = None);
  (match Session_cmd.delete store "ses_newer" with
   | Error "Session not found: ses_newer" -> ()
   | _ -> assert false);
  print_endline "test_session_cmd ok"
