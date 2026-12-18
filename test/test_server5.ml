open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let request_of method_ path ?(body = "") () =
  match
    Http_server.parse_request
      (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
         method_ path (String.length body) body)
  with
  | Ok request -> request
  | Error message -> failwith message

let temp_dir () =
  let dir = Filename.temp_file "server5" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

let string_field name json =
  match Json.find name json with Some (Json.String s) -> s | _ -> ""

let int_field name json =
  match Json.find name json with
  | Some value -> Json.as_int value
  | None -> None

let () =
  let dir = temp_dir () in
  (* web UI fallback *)
  let handler _ _ _ = None in
  let response =
    Http_server.handle ~handler (request_of "GET" "/provider" ())
  in
  (* No web bundle in this build: explicit 404 page, not the
     shell snapshot whose assets would white-screen. *)
  assert_true "web fallback 404 no bundle" (response.status = 404);
  assert_true "web fallback html" (contains response.body "<html");
  assert_true "web fallback content-type"
    (List.assoc_opt "content-type" response.headers
     = Some "text/html");
  let response =
    Http_server.handle ~handler (request_of "GET" "/api/nope" ())
  in
  assert_true "api unknown 404" (response.status = 404);
  let response =
    Http_server.handle ~handler (request_of "POST" "/provider" ())
  in
  assert_true "non-get web 405" (response.status = 405);

  (* command/synthetic wake *)
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store ~id:"ses_wake" () with
    | Ok session -> session
    | Error _ -> failwith "session create"
  in
  ignore session;
  let wakes = ref [] in
  let ctx =
    Server_handlers.make_context ~directory:dir
      ~prompt_wake:(fun id -> wakes := id :: !wakes)
      store
  in
  let call method_ path body =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of method_ path ~body ())
  in
  let response =
    call "POST" "/api/session/ses_wake/synthetic"
      {|{"text":"note"}|}
  in
  assert_true "synthetic 200" (response.status = 200);
  assert_true "synthetic woke" (!wakes = [ "ses_wake" ]);
  let response =
    call "POST" "/api/session/ses_wake/synthetic"
      {|{"text":"quiet","resume":false}|}
  in
  assert_true "synthetic resume false 200" (response.status = 200);
  assert_true "synthetic resume false no wake" (!wakes = [ "ses_wake" ]);
  Server_handlers.command_hook :=
    Some (fun ~session_id:_ ~name ~text:_ ~payload:_ ->
        if name = "init" then Ok () else Error ("not_found", "no"));
  let response =
    call "POST" "/api/session/ses_wake/command"
      {|{"name":"init","text":""}|}
  in
  assert_true "command ok" (response.status < 300);
  assert_true "command woke" (List.length !wakes = 2);
  Server_handlers.command_hook := None;

  (* turn failure shape *)
  let session =
    match Session_store.get store "ses_wake" with
    | Some session -> session
    | None -> failwith "session get"
  in
  Session.record_turn_failure session "boom";
  let history = Session.history session in
  let kinds = List.map Message.type_name history in
  assert_true "assistant+idle appended"
    (List.rev kinds |> List.hd = "idle"
     && List.nth (List.rev kinds) 1 = "assistant");
  let json =
    Session_cmd.json_of_message_json
      (Message_json.to_json (List.hd (List.rev history)))
  in
  assert_true "idle failed" (string_field "outcome" json = "failed");
  assert_true "idle error" (contains (Json.to_string json) "boom");
  assert_true "session outcome failed" (session.outcome = Some "failed");

  (* automation defer + event *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.set_flags state
    (Json.Object [ ("automations", Json.Bool true) ]);
  let now = now_ms () in
  let failing =
    Json.Object
      [
        ("id", Json.String "aut_fail");
        ("name", Json.String "fail");
        ("directory", Json.String dir);
        ( "trigger",
          Json.Object
            [
              ("type", Json.String "every");
              ("every", Json.String "5 minutes");
            ] );
        ("tz", Json.String "UTC");
        ( "action",
          Json.Object
            [
              ("type", Json.String "shell");
              ("command", Json.String "exit 3");
            ] );
        ("status", Json.String "active");
        ("nextDueAt", Json.Number (string_of_int (now - 1000)));
        ("runCount", Json.Number "0");
      ]
  in
  Server_gap.seed state "automation" [ failing ];
  let ran = Server_gap.automation_tick state ~now in
  assert_true "failed tick ran" (List.length ran = 1);
  let updated = List.hd ran in
  assert_true "failed outcome" (string_field "lastOutcome" updated = "failed");
  assert_true "defer retryAt +5m"
    (int_field "retryAt" updated = Some (now + 300_000));
  assert_true "defer keeps nextDue"
    (int_field "nextDueAt" updated = Some (now - 1000));
  assert_true "defer runCount kept"
    (int_field "runCount" updated = Some 0);
  assert_true "retry gate blocks tick"
    (Server_gap.automation_tick state ~now:(now + 60_000) = []);
  (* event automation *)
  let event_item =
    Json.Object
      [
        ("id", Json.String "aut_event");
        ("name", Json.String "watch");
        ("directory", Json.String dir);
        ( "trigger",
          Json.Object
            [
              ("type", Json.String "event");
              ("server", Json.String "srv");
              ("event", Json.String "ping");
            ] );
        ("tz", Json.String "UTC");
        ( "action",
          Json.Object
            [
              ("type", Json.String "shell");
              ("command", Json.String "echo pong");
            ] );
        ("status", Json.String "active");
        ("runCount", Json.Number "0");
      ]
  in
  Server_gap.seed state "automation" [ event_item ];
  let event =
    Json.Object
      [
        ("id", Json.String "evt_1");
        ("timestamp", Json.Number (string_of_int now));
        ("data", Json.Object [ ("x", Json.Number "1") ]);
      ]
  in
  let ran =
    Server_gap.automation_event state ~server:"srv" ~event_name:"ping"
      ~event
  in
  assert_true "event ran" (List.length ran = 1);
  assert_true "event fired"
    (string_field "lastOutcome" (List.hd ran) = "fired");
  assert_true "event output"
    (contains (string_field "lastOutput" (List.hd ran)) "pong");
  assert_true "event mismatch none"
    (Server_gap.automation_event state ~server:"srv" ~event_name:"other"
       ~event
     = []);
  print_endline "test_server5 ok"
