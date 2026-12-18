open Ocaml_opencode_lib

let text_turn text =
  [
    Turn.Text_start { id = "t1"; native = None };
    Turn.Text_delta { id = "t1"; text; native = None };
    Turn.Text_end { id = "t1"; text = Some text; native = None };
    Turn.Finish
      {
        finish = { reason = Turn.Stop; detail = None; raw = None };
        usage = None;
        native = None;
      };
  ]

let tool_turn =
  [
    Turn.Tool_call
      {
        id = "call1";
        name = "read";
        namespace = None;
        input =
          Message.Object [ ("path", Message.String "hello.txt") ];
        providerExecuted = None;
        native = None;
      };
    Turn.Finish
      {
        finish = { reason = Turn.Tool_calls; detail = None; raw = None };
        usage = None;
        native = None;
      };
  ]

let make_runner ?title_provider ?on_event provider =
  let store = Session_store.create_store () in
  let agents = Agent.registry_of (Agent.builtins ~home:"/home/test" ()) in
  let runner =
    Session_runner.create ~store ~agents ~cwd:(Sys.getcwd ()) ~provider
      ?title_provider ?on_event ~sleep_ms:(fun _ -> ()) ()
  in
  (store, runner)

let new_session store =
  match Session_store.create store () with
  | Ok session -> session
  | Error _ -> assert false

let types session =
  List.map Message.type_name (Session.history session)

let () =
  (* admission: unknown session, idempotent id, cross-session conflict *)
  let store, runner = make_runner (fun _ -> Ok (text_turn "hi")) in
  let session = new_session store in
  let sid = Session.id session in
  (match Session_runner.admit runner ~session_id:"ses_missing" "x" with
  | Error message -> assert (message = "Session not found: ses_missing")
  | Ok _ -> assert false);
  let first =
    match Session_runner.admit runner ~session_id:sid ~id:"msg_fixed" "one" with
    | Ok item -> item
    | Error _ -> assert false
  in
  let again =
    match
      Session_runner.admit runner ~session_id:sid ~id:"msg_fixed" "changed"
    with
    | Ok item -> item
    | Error _ -> assert false
  in
  assert (first == again && again.text = "one");
  let other = new_session store in
  (match
     Session_runner.admit runner ~session_id:(Session.id other)
       ~id:"msg_fixed" "x"
   with
  | Error message ->
      assert
        (message
        = "Prompt message ID conflicts with an existing durable record: \
           msg_fixed")
  | Ok _ -> assert false);
  (* drain promotes, runs one step, appends assistant + idle *)
  (match Session_runner.drain runner ~session_id:sid () with
  | Ok Session_runner.Succeeded -> ()
  | _ -> assert false);
  assert (types session = [ "user"; "assistant"; "idle" ]);
  assert (Session_runner.pending runner sid = []);
  assert (not (Session_runner.is_active runner sid));
  (* idle interrupt is a no-op *)
  assert (not (Session_runner.interrupt runner sid));
  (* no work *)
  (match Session_runner.drain runner ~session_id:sid () with
  | Ok Session_runner.No_work -> ()
  | _ -> assert false);

  (* queue: only head promoted per drain; steer jumps ahead *)
  let store, runner = make_runner (fun _ -> Ok (text_turn "ok")) in
  let session = new_session store in
  let sid = Session.id session in
  ignore
    (Session_runner.admit runner ~session_id:sid
       ~delivery:Session_runner.Queue "q1");
  ignore
    (Session_runner.admit runner ~session_id:sid
       ~delivery:Session_runner.Queue "q2");
  ignore (Session_runner.drain runner ~session_id:sid ());
  assert (List.length (Session_runner.pending runner sid) = 1);
  ignore (Session_runner.admit runner ~session_id:sid "steer1");
  ignore (Session_runner.drain runner ~session_id:sid ());
  let user_texts =
    Session.history session
    |> List.filter_map (function
         | Message.User m -> Some m.text
         | _ -> None)
  in
  assert (user_texts = [ "q1"; "steer1" ]);

  (* retry: retryable failure then success; delays recorded *)
  let attempts = ref 0 in
  let delays = ref [] in
  let provider _ =
    incr attempts;
    if !attempts < 3 then
      Error
        (Session_runner.provider_error ~retryable:true
           {
             Message.type_ = "rate-limit";
             message = "slow down";
             status = Some 429;
             retryAfterMs = Some 5000;
           })
    else Ok (text_turn "recovered")
  in
  let store, runner =
    make_runner
      ~on_event:(function
        | Session_runner.Retry_scheduled { delay_ms; attempt; _ } ->
            delays := (attempt, delay_ms) :: !delays
        | _ -> ())
      provider
  in
  let session = new_session store in
  (match
     Session_runner.prompt runner ~session_id:(Session.id session) "go"
   with
  | Ok Session_runner.Succeeded -> ()
  | _ -> assert false);
  assert (!attempts = 3);
  assert (List.rev !delays = [ (2, 5000); (3, 5000) ]);

  (* retry policy pure checks *)
  let err type_ retryable =
    Session_runner.provider_error ~retryable
      { Message.type_ = type_; message = "m"; status = None; retryAfterMs = None }
  in
  assert (Session_runner.retry_delay_ms ~jitter:(fun () -> 1.0) ~retry_index:0 (err "x" true) = 2000);
  assert (Session_runner.retry_delay_ms ~jitter:(fun () -> 1.0) ~retry_index:1 (err "x" true) = 4000);
  assert (Session_runner.retry_delay_ms ~jitter:(fun () -> 1.0) ~retry_index:5 (err "x" true) = 10000);
  let cert =
    Session_runner.provider_error ~code:"CERT_HAS_EXPIRED" ~retryable:true
      {
        Message.type_ = "network";
        message = "certificate verify failed";
        status = None;
        retryAfterMs = None;
      }
  in
  assert (Session_runner.is_certificate_failure cert);

  (* non-retryable failure settles idle failed *)
  let store, runner =
    make_runner (fun _ ->
        Error
          (Session_runner.provider_error
             {
               Message.type_ = "auth";
               message = "bad key";
               status = Some 401;
               retryAfterMs = None;
             }))
  in
  let session = new_session store in
  (match
     Session_runner.prompt runner ~session_id:(Session.id session) "go"
   with
  | Ok (Session_runner.Failed error) -> assert (error.message = "bad key")
  | _ -> assert false);
  assert (types session = [ "user"; "idle" ]);

  (* interrupt during provider call settles interrupted *)
  let runner_ref = ref None in
  let store, runner =
    make_runner (fun request ->
        (match !runner_ref with
        | Some runner ->
            assert (Session_runner.interrupt runner request.session_id)
        | None -> ());
        Ok (text_turn "partial"))
  in
  runner_ref := Some runner;
  let session = new_session store in
  (match
     Session_runner.prompt runner ~session_id:(Session.id session) "go"
   with
  | Ok Session_runner.Interrupted -> ()
  | _ -> assert false);
  assert (types session = [ "user"; "assistant"; "idle" ]);

  (* tool step continues to a second provider step *)
  let dir = Filename.temp_file "runner" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let oc = open_out (Filename.concat dir "hello.txt") in
  output_string oc "hello world";
  close_out oc;
  let steps = ref 0 in
  let store = Session_store.create_store () in
  let agents = Agent.registry_of (Agent.builtins ~home:"/home/test" ()) in
  let runner =
    Session_runner.create ~store ~agents ~cwd:dir
      ~provider:(fun _ ->
        incr steps;
        if !steps = 1 then Ok tool_turn else Ok (text_turn "done"))
      ~sleep_ms:(fun _ -> ()) ()
  in
  let session = new_session store in
  (match
     Session_runner.prompt runner ~session_id:(Session.id session) "read it"
   with
  | Ok Session_runner.Succeeded -> ()
  | _ -> assert false);
  assert (!steps = 2);
  assert (types session = [ "user"; "assistant"; "assistant"; "idle" ]);

  (* title generation trigger: root untitled only, truncated *)
  let store, runner =
    make_runner
      ~title_provider:(fun _ -> Some (String.make 150 'x'))
      (fun _ -> Ok (text_turn "hi"))
  in
  let session = new_session store in
  ignore (Session_runner.prompt runner ~session_id:(Session.id session) "go");
  (match session.title with
  | Some title -> assert (String.length title = 100)
  | None -> assert false);
  print_endline "test_session_runner ok"
