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
  (* Assistant snapshot/native/retry round trip (session-message.ts) *)
  let model = Message.parse_model_ref "anthropic/claude-sonnet-4" in
  let assistant =
    Message.assistant ~agent:"build" ~model
      ~snapshot:
        {
          Message.start = Some "snap_start";
          end_ = Some "snap_end";
          files = Some [ "a.txt"; "b.txt" ];
        }
      ~finish:"stop"
      ~native:[ ("phase", Message.String "final_answer") ]
      ~retry:
        {
          Message.attempt = 2;
          at = 1_700_000_000_000L;
          error =
            {
              Message.type_ = "provider.rate-limit";
              message = "slow down";
              status = Some 429;
              retryAfterMs = Some 1000;
            };
        }
      ~time_completed:1_700_000_001_000L
      [ Message.Text { text = "hi"; native = None } ]
  in
  let encoded = Message_json.to_json assistant in
  (match Message_json.of_json encoded with
   | Ok (Message.Assistant m) ->
       assert (m.snapshot <> None);
       let snap = Option.get m.snapshot in
       assert (snap.start = Some "snap_start" && snap.end_ = Some "snap_end");
       assert (snap.files = Some [ "a.txt"; "b.txt" ]);
       assert (m.native = Some [ ("phase", Message.String "final_answer") ]);
       let retry = Option.get m.retry in
       assert (retry.attempt = 2 && retry.at = 1_700_000_000_000L);
       assert (retry.error.status = Some 429)
   | _ -> assert false);
  (* schema field order: content, snapshot, finish, native, retry *)
  (match encoded with
   | Message.Object fields ->
       let names = List.map fst fields in
       let index name =
         let rec go i = function
           | [] -> -1
           | x :: _ when x = name -> i
           | _ :: rest -> go (i + 1) rest
         in
         go 0 names
       in
       assert (index "content" < index "snapshot");
       assert (index "snapshot" < index "finish");
       assert (index "finish" < index "native");
       assert (index "native" < index "retry")
   | _ -> assert false);
  (* compaction native: extra keys survive, messages optional *)
  let compaction_json =
    Message.Object
      [
        ("id", Message.String "msg_compact");
        ("time", Message.Object [ ("created", Message.Float 1700000000000.) ]);
        ("type", Message.String "compaction");
        ("status", Message.String "completed");
        ("reason", Message.String "auto");
        ( "native",
          Message.Object
            [
              ("provider", Message.String "openai");
              ("messages", Message.Array [ Message.String "window" ]);
            ] );
        ("summary", Message.String "sum");
      ]
  in
  (match Message_json.of_json compaction_json with
   | Ok (Message.Compaction { status = Message.Compaction_completed c; _ }) ->
       assert (c.native_messages = Some [ Message.String "window" ]);
       assert (c.native_extra = [ ("provider", Message.String "openai") ]);
       let re = Message_json.to_json (get_ok (Message_json.of_json compaction_json)) in
       (match re with
        | Message.Object fields -> (
            match List.assoc_opt "native" fields with
            | Some (Message.Object native) ->
                assert (List.mem_assoc "provider" native);
                assert (List.mem_assoc "messages" native)
            | _ -> assert false)
        | _ -> assert false)
   | _ -> assert false);
  (* native without messages is a valid record, not an error *)
  let native_only =
    Message.Object
      [
        ("id", Message.String "msg_compact2");
        ("time", Message.Object [ ("created", Message.Float 1700000000000.) ]);
        ("type", Message.String "compaction");
        ("status", Message.String "completed");
        ("reason", Message.String "manual");
        ("native", Message.Object [ ("checkpoint", Message.String "x") ]);
        ("summary", Message.String "sum");
      ]
  in
  (match Message_json.of_json native_only with
   | Ok (Message.Compaction { status = Message.Compaction_completed c; _ }) ->
       assert (c.native_messages = None);
       assert (c.native_extra = [ ("checkpoint", Message.String "x") ])
   | _ -> assert false);
  (* is_settled: running shell/compaction excluded from export *)
  let store = Session_store.create_store () in
  let session =
    get_ok (Session_store.create store ~id:"ses_par35" ~title:"T" ())
  in
  session.Session.cost <- 1.5;
  session.Session.tokens <-
    {
      Session.input = 10;
      output = 20;
      reasoning = 3;
      cache_read = 4;
      cache_write = 5;
    };
  session.Session.metadata <- Some [ ("secret", Json.String "meta-secret") ];
  session.Session.revert <-
    Some
      {
        Session.messageID = "msg_x";
        partID = None;
        snapshot = Some "snap";
        files =
          Some
            [
              Json.Object
                [
                  ("file", Json.String "secret.txt");
                  ("patch", Json.String "secret patch");
                ];
            ];
      };
  ignore
    (Session.add_message session
       (Message.User
          {
            base = Message.base ();
            text = "prompt secret";
            files =
              Some
                [
                  Message.Object
                    [
                      ("type", Message.String "file");
                      ("data", Message.String "aGVsbG8=");
                      ("name", Message.String "secret-name.txt");
                      ("description", Message.String "secret desc");
                      ( "mention",
                        Message.Object
                          [ ("text", Message.String "@secret-name.txt") ] );
                    ];
                ];
            agents =
              Some
                [
                  Message.Object
                    [
                      ("name", Message.String "secret-agent");
                      ( "mention",
                        Message.Object
                          [ ("text", Message.String "@secret-agent") ] );
                    ];
                ];
            skills =
              Some
                [
                  Message.Object
                    [
                      ("name", Message.String "secret-skill");
                      ("text", Message.String "secret skill text");
                    ];
                ];
          }));
  ignore
    (Session.add_message session
       (Message.shell ~shellID:"sh_1" ~command:"ls" ~status:"running" ()));
  ignore
    (Session.add_message session
       (Message.Compaction
          {
            base = Message.base ();
            reason = "auto";
            status = Message.Compaction_running { summary = "wip" };
          }));
  ignore (Session.add_message session assistant);
  let exported =
    get_ok
      (Session_cmd.export_by_id store ~project_id:"proj" ~directory:"/tmp/p"
         "ses_par35")
  in
  assert (not (contains exported "\"running\""));
  assert (contains exported "snap_start");
  let sanitized =
    get_ok
      (Session_cmd.export_by_id store ~project_id:"proj" ~directory:"/tmp/p"
         ~sanitize:true "ses_par35")
  in
  List.iter
    (fun secret ->
      assert (not (contains sanitized secret)))
    [
      "prompt secret";
      "aGVsbG8=";
      "secret-name";
      "secret desc";
      "secret-agent";
      "secret-skill";
      "secret skill text";
      "meta-secret";
      "secret.txt";
      "secret patch";
    ];
  assert (contains sanitized "[redacted:file-name:0]");
  assert (contains sanitized "[redacted:agent-name:0]");
  assert (contains sanitized "[redacted:skill-name:0]");
  assert (contains sanitized "session-metadata:ses_par35");
  assert (contains sanitized "[redacted:revert-file:0]");
  assert (contains sanitized "\"source\"");
  (* import preserves cost/tokens/metadata, clamps busy/viewed *)
  let payload =
    {|{"info":{"id":"ses_imported","projectID":"proj","agent":"build","cost":2.5,"tokens":{"input":11,"output":22,"reasoning":3,"cache":{"read":4,"write":5}},"outcome":"succeeded","time":{"created":1700000000000,"updated":1700000001000,"busy":1700000005000,"idle":1700000003000,"viewed":1700000009000,"archived":1700000010000},"title":"Imported","location":{"directory":"/tmp/p"},"metadata":{"k":"v"},"permissions":[{"action":"read","resource":"*","effect":"allow"}]},"messages":[]}|}
  in
  let store2 = Session_store.create_store () in
  (match get_ok (Session_cmd.import_into store2 payload) with
   | Session_cmd.Imported "ses_imported" -> ()
   | _ -> assert false);
  let imported = Option.get (Session_store.get store2 "ses_imported") in
  assert (imported.Session.cost = 2.5);
  assert (imported.Session.tokens.input = 11);
  assert (imported.Session.tokens.cache_write = 5);
  assert (imported.Session.metadata = Some [ ("k", Json.String "v") ]);
  assert (imported.Session.permissions <> None);
  assert (imported.Session.outcome = Some "succeeded");
  assert (imported.Session.time_busy = Some 1_700_000_003_000L);
  assert (imported.Session.time_viewed = Some 1_700_000_003_000L);
  assert (imported.Session.time_archived = Some 1_700_000_010_000L);
  assert (imported.Session.time_created = 1_700_000_000_000L);
  assert (imported.Session.time_updated > 1_700_000_001_000L);
  (* outcome without idle is dropped *)
  let payload2 =
    {|{"info":{"id":"ses_imported2","projectID":"proj","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"outcome":"failed","time":{"created":1700000000000,"updated":1700000001000,"busy":1700000005000},"location":{"directory":"/tmp/p"}},"messages":[]}|}
  in
  ignore (get_ok (Session_cmd.import_into store2 payload2));
  let imported2 = Option.get (Session_store.get store2 "ses_imported2") in
  assert (imported2.Session.outcome = None);
  assert (imported2.Session.time_busy = None);
  (* title truncate counts UTF-16 units, never splits a code point *)
  assert (Message.truncate_title "short" = "short");
  let cjk = String.concat "" (List.init 40 (fun _ -> "\228\184\173")) in
  (* 40 CJK chars = 40 units, under the limit: unchanged *)
  assert (Message.truncate_title cjk = cjk);
  let long_cjk = String.concat "" (List.init 120 (fun _ -> "\228\184\173")) in
  let truncated = Message.truncate_title long_cjk in
  (* 97 units of CJK + "..." *)
  assert (String.length truncated = (97 * 3) + 3);
  let emoji = String.concat "" (List.init 60 (fun _ -> "\240\159\152\128")) in
  (* 60 emoji = 120 units; head 97 units = 48 emoji (96 units) *)
  let truncated_emoji = Message.truncate_title emoji in
  assert (String.length truncated_emoji = (48 * 4) + 3);
  (* exact root fallback only *)
  let fallback_session =
    Session.create ~time_created:1_700_000_000_000L
      ~title:"New session - 2023-11-14T22:13:20.000Z" "ses_fb"
  in
  assert (Session.is_exact_root_fallback fallback_session);
  let renamed =
    Session.create ~time_created:1_700_000_000_000L
      ~title:"New session - my own title" "ses_fb2"
  in
  assert (not (Session.is_exact_root_fallback renamed));
  print_endline "test_par35 ok"
