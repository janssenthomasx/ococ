(* par118: session fork/import/export dual-serve vs original
   v2.5.1 (fresh HOME, shell messages):
   - fork {} / {before} boundaries, empty-session 400
     empty_session, bad before 404 MessageNotFoundError, payload
     decode errors, agent/model/title inheritance all matched.
   - export shape + sanitize=false/extra query matched; import
     roundtrip 409 Session already exists, fresh import 200,
     empty messages 200 matched.
   - Diffs fixed: export ?sanitize=true left info title and
     location.directory in plaintext (original redacts
     session-title/session-directory/session-metadata/revert
     files); import of already-owned message ids answered 400
     InvalidRequestError instead of 409 ConflictError+resource;
     import payload decode: info.id numeric/bad prefix and
     messages[i] union/id errors were generic instead of
     Session.ID / starting-with-"ses" / Session.Message.Info /
     Session.Message.ID wording. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par118: " ^ name)

let contains haystack needle =
  let hl = String.length haystack and nl = String.length needle in
  let rec go i =
    i + nl <= hl && (String.sub haystack i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

let request_of method_ path ?(body = "") () =
  match
    Http_server.parse_request
      (Printf.sprintf
         "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
         method_ path (String.length body) body)
  with
  | Ok request -> request
  | Error message -> failwith message

let () =
  let dir = Filename.temp_file "par118" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1" store
  in
  let bus = Server_sse.create_bus () in
  let producer = Server_events.of_context ctx bus in
  let call method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_events.handler ctx producer)
      (request_of method_ path ~body ())
  in
  let sid = "ses_par118src" in
  let response =
    call "POST" "/api/session"
      ~body:(Printf.sprintf {|{"id":"%s","title":"secret title"}|} sid) ()
  in
  check "create" (response.status < 300);
  let session =
    match Session_store.get store sid with
    | Some session -> session
    | None -> failwith "par118: missing session"
  in
  session.Session.metadata <-
    Some [ ("k", Json.String "v") ];
  let message =
    Message.User
      {
        base =
          {
            Message.id = "msg_par118_1";
            metadata = None;
            time_created = Message.now_ms ();
          };
        text = "hello";
        files = None;
        agents = None;
        skills = None;
      }
  in
  session.Session.messages_rev <- [ message ];
  (* export sanitize redacts info *)
  let response =
    call "GET"
      ("/api/experimental/session/" ^ sid ^ "/export?sanitize=true") ()
  in
  check "export sanitize status" (response.status = 200);
  check "title redacted"
    (contains response.body
       ("[redacted:session-title:" ^ sid ^ "]"));
  check "title not plaintext"
    (not (contains response.body "secret title"));
  check "directory redacted"
    (contains response.body
       ("/[redacted:session-directory:" ^ sid ^ "]"));
  check "metadata redacted"
    (contains response.body ("session-metadata:" ^ sid));
  (* import owned message ids -> 409 ConflictError *)
  let export_body =
    (call "GET" ("/api/experimental/session/" ^ sid ^ "/export") ()).body
  in
  let payload =
    match Json.parse export_body with
    | Ok json -> (
        match Json.find "data" json with
        | Some data -> Json.to_string data
        | None -> failwith "par118: export data")
    | Error _ -> failwith "par118: export parse"
  in
  let renamed =
    (* new session id, same message ids *)
    let needle = sid in
    let rec replace s =
      if contains s needle then
        let i =
          let rec find i =
            if String.sub s i (String.length needle) = needle then i
            else find (i + 1)
          in
          find 0
        in
        replace
          (String.sub s 0 i ^ "ses_par118dst"
          ^ String.sub s
              (i + String.length needle)
              (String.length s - i - String.length needle))
      else s
    in
    replace payload
  in
  let response =
    call "POST" "/api/experimental/session/import" ~body:renamed ()
  in
  check "import conflict status" (response.status = 409);
  check "import conflict tag"
    (contains response.body {|"ConflictError"|});
  check "import conflict resource"
    (contains response.body {|"resource":"ses_par118dst"|});
  check "import conflict message"
    (contains response.body
       "Session messages already exist: ses_par118dst");
  (* import payload decode wording *)
  let expect_error name body needle =
    let response =
      call "POST" "/api/experimental/session/import" ~body ()
    in
    check (name ^ " status") (response.status = 400);
    check name (contains response.body needle)
  in
  expect_error "id numeric"
    {|{"info":{"id":5,"projectID":"p"},"messages":[]}|}
    {|Expected Session.ID\n  at [\"info\"][\"id\"]|};
  expect_error "id bad prefix"
    {|{"info":{"id":"xyz","projectID":"p"},"messages":[]}|}
    {|Expected a string starting with \"ses\"\n  at [\"info\"][\"id\"]|};
  expect_error "message non-object"
    {|{"info":{"id":"ses_par118a","projectID":"p"},"messages":[5]}|}
    {|Expected Session.Message.Info\n  at [\"messages\"][0]|};
  expect_error "message no type"
    {|{"info":{"id":"ses_par118b","projectID":"p"},"messages":[{"id":"x"}]}|}
    {|Expected Session.Message.Info\n  at [\"messages\"][0]|};
  expect_error "message bad id"
    {|{"info":{"id":"ses_par118c","projectID":"p"},"messages":[{"id":"x","type":"shell"}]}|}
    {|Expected a string starting with \"msg_\"\n  at [\"messages\"][0][\"id\"]|};
  expect_error "message id numeric"
    {|{"info":{"id":"ses_par118d","projectID":"p"},"messages":[{"id":5,"type":"shell"}]}|}
    {|Expected Session.Message.ID\n  at [\"messages\"][0][\"id\"]|};
  expect_error "message id missing"
    {|{"info":{"id":"ses_par118e","projectID":"p"},"messages":[{"type":"shell"}]}|}
    {|Missing key\n  at [\"messages\"][0][\"id\"]|};
  print_endline "par118 ok"
