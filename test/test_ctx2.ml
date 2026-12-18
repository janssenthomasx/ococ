open Ocaml_opencode_lib

(* Context cross-talk matrix for the non-TUI entry points.
   Every scenario asserts the same invariants with a mock/recorded
   transport: the request history is exactly the target session's
   history, the new prompt is present exactly once, the reply
   settles on the target session, and other sessions are untouched.
   Scenarios: run new/--continue/--session/--fork, mini /new and
   interleaved mini states, serve prompt on two sessions
   concurrently, ACP new/prompt interleave + fork + load/resume
   attach + close, session import follow-up (export = the share
   artifact; session.share itself is deprecated/removed). *)

let check name condition =
  if not condition then failwith ("ctx2: " ^ name)

let texts session = List.map Message.text_of (Session.history session)

let count_text session text =
  List.length (List.filter (fun t -> t = text) (texts session))

let loc directory = { Session.directory; workspaceID = None }

let sink () =
  {
    Run_cmd.stdout = (fun _ -> ());
    stderr = (fun _ -> ());
    is_tty = false;
  }

let parse_ok args =
  match Run_cmd.parse args with
  | Ok options -> options
  | Error message -> failwith ("parse: " ^ message)

(* Mock run transport: records (session_id, history texts) exactly
   as the real transport would read them from the store, then
   streams a one-step text reply. *)
let run_mock store seen reply (request : Run_cmd.request) emit =
  let history =
    match Session_store.get store request.session_id with
    | Some session -> texts session
    | None -> [ "<missing>" ]
  in
  seen := !seen @ [ (request.session_id, history) ];
  List.iter emit
    [
      Turn.Step_start { index = 0 };
      Turn.Text_start { id = "t1"; native = None };
      Turn.Text_delta { id = "t1"; text = reply; native = None };
      Turn.Text_end { id = "t1"; text = None; native = None };
      Turn.Finish
        {
          finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
          usage = None;
          native = None;
        };
    ];
  Ok ()

let run store seen reply ~directory args =
  Run_cmd.execute ~store ~transport:(run_mock store seen reply)
    ~sink:(sink ()) ~directory (parse_ok args)

let seed store id ~directory ~updated messages =
  let session =
    Session.create ~projectID:"proj-ctx" ~location:(loc directory)
      ~title:("title " ^ id) id
  in
  List.iter
    (fun (role, text) ->
      if role = "user" then Session.add_user session text
      else Session.add_assistant session text)
    messages;
  session.Session.time_updated <- updated;
  ignore (Session_store.put store session);
  session

let () =
  (* ---------- run: new session ---------- *)
  let store = Session_store.create_store () in
  let other =
    seed store "ses_other" ~directory:"/work" ~updated:9000L
      [ ("user", "other question"); ("assistant", "other answer") ]
  in
  let seen = ref [] in
  let outcome = run store seen "fresh reply" ~directory:"/work" [ "hello fresh" ] in
  check "run new exit" (outcome.exit_code = 0);
  let fresh_id = Option.get outcome.session_id in
  check "run new id" (fresh_id <> "ses_other");
  check "run new history" (!seen = [ (fresh_id, [ "hello fresh" ]) ]);
  let fresh = Option.get (Session_store.get store fresh_id) in
  check "run new location" (fresh.Session.location.directory = "/work");
  check "run new reply settles"
    (count_text fresh "fresh reply" = 1
    && count_text fresh "hello fresh" = 1);
  check "run new other untouched"
    (texts other = [ "other question"; "other answer" ]);

  (* ---------- run: --continue picks this directory, not archived ---------- *)
  let store = Session_store.create_store () in
  let _elsewhere =
    seed store "ses_else" ~directory:"/elsewhere" ~updated:9999L
      [ ("user", "elsewhere question") ]
  in
  let archived =
    seed store "ses_arch" ~directory:"/work" ~updated:8888L
      [ ("user", "archived question") ]
  in
  archived.Session.time_archived <- Some 8888L;
  let mine =
    seed store "ses_mine" ~directory:"/work" ~updated:7777L
      [ ("user", "my question"); ("assistant", "my answer") ]
  in
  let seen = ref [] in
  let outcome =
    run store seen "continued reply" ~directory:"/work" [ "-c"; "follow up" ]
  in
  check "continue target" (outcome.session_id = Some "ses_mine");
  check "continue history"
    (!seen
    = [ ("ses_mine", [ "my question"; "my answer"; "follow up" ]) ]);
  check "continue reply own session"
    (count_text mine "continued reply" = 1);

  (* ---------- run: --session <id> ---------- *)
  let seen = ref [] in
  let outcome =
    run store seen "else reply" ~directory:"/work"
      [ "-s"; "ses_else"; "else follow" ]
  in
  check "session target" (outcome.session_id = Some "ses_else");
  check "session history"
    (!seen = [ ("ses_else", [ "elsewhere question"; "else follow" ]) ]);
  check "session prompt once"
    (count_text (Option.get (Session_store.get store "ses_else"))
       "else follow"
     = 1);

  (* ---------- run: --fork ---------- *)
  let source_ids = List.map Message.id (Session.history mine) in
  let source_texts = texts mine in
  let seen = ref [] in
  let outcome =
    run store seen "fork reply" ~directory:"/work"
      [ "-s"; "ses_mine"; "--fork"; "branch question" ]
  in
  let fork_id = Option.get outcome.session_id in
  check "fork new id" (fork_id <> "ses_mine");
  check "fork from" (outcome.forked_from = Some "ses_mine");
  check "fork history"
    (!seen = [ (fork_id, source_texts @ [ "branch question" ]) ]);
  let forked = Option.get (Session_store.get store fork_id) in
  check "fork source untouched" (texts mine = source_texts);
  check "fork inherits project/location"
    (forked.Session.projectID = "proj-ctx"
    && forked.Session.location.directory = "/work");
  check "fork title" (forked.Session.title = Some "title ses_mine (fork #1)");
  check "fork boundary"
    (match forked.Session.fork with
     | Some fork -> fork.Session.sessionID = "ses_mine"
     | None -> false);
  let fork_ids = List.map Message.id (Session.history forked) in
  check "fork message ids fresh"
    (List.for_all (fun id -> not (List.mem id source_ids)) fork_ids);
  check "fork reply own session" (count_text forked "fork reply" = 1);

  (* ---------- mini: /new fresh session, old preserved ---------- *)
  let mini_old =
    Session.create ~projectID:"proj-ctx" ~location:(loc "/work") "ses_mini"
  in
  Session.add_user mini_old "evaluate this codebase";
  Session.add_assistant mini_old "Engineering Assessment: old";
  let options =
    {
      Mini.default_options with
      model = Some "opencode/some-model";
      directory = "/work";
    }
  in
  let state = Mini_live.create ~options mini_old in
  let mini_seen = ref [] in
  let mini_transport (request : Mini_live.request) emit _ask =
    mini_seen :=
      !mini_seen
      @ [ (request.session_id, request.session, texts request.session) ];
    List.iter emit
      [
        Turn.Step_start { index = 0 };
        Turn.Text_delta
          { id = "t1"; text = "mini reply: " ^ request.prompt; native = None };
        Turn.Finish
          {
            finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
            usage = None;
            native = None;
          };
      ];
    Ok ()
  in
  let state, action = Mini_live.run state mini_transport "/new" in
  check "mini /new action" (action = Mini_live.New_session);
  let mini_fresh = state.Mini_live.mini.Mini.session in
  check "mini /new fresh id" (Session.id mini_fresh <> "ses_mini");
  check "mini /new empty" (Session.history mini_fresh = []);
  check "mini /new inherits"
    (mini_fresh.Session.projectID = "proj-ctx"
    && mini_fresh.Session.location.directory = "/work");
  check "mini old preserved"
    (texts mini_old
    = [ "evaluate this codebase"; "Engineering Assessment: old" ]);
  let state, _ =
    Mini_live.run state mini_transport "what model are you?"
  in
  (match !mini_seen with
   | [ (id, session, history) ] ->
       check "mini request targets fresh"
         (id = Session.id mini_fresh && session == mini_fresh);
       check "mini history only new prompt"
         (history = [ "what model are you?" ])
   | _ -> failwith "ctx2: mini transport calls");
  check "mini reply on fresh"
    (count_text mini_fresh "mini reply: what model are you?" = 1);
  check "mini old still untouched"
    (texts mini_old
    = [ "evaluate this codebase"; "Engineering Assessment: old" ]);
  ignore state;

  (* ---------- mini: two states interleaved ---------- *)
  let a = Session.create ~location:(loc "/work") "ses_mini_a" in
  Session.add_user a "a first";
  let b = Session.create ~location:(loc "/work") "ses_mini_b" in
  Session.add_user b "b first";
  mini_seen := [];
  let state_a = Mini_live.create ~options a in
  let state_b = Mini_live.create ~options b in
  let state_a, _ = Mini_live.run state_a mini_transport "a second" in
  let state_b, _ = Mini_live.run state_b mini_transport "b second" in
  let _state_a, _ = Mini_live.run state_a mini_transport "a third" in
  ignore state_b;
  check "mini interleave histories"
    (List.map (fun (id, _, history) -> (id, history)) !mini_seen
    = [
        ("ses_mini_a", [ "a first"; "a second" ]);
        ("ses_mini_b", [ "b first"; "b second" ]);
        ( "ses_mini_a",
          [
            "a first";
            "a second";
            "mini reply: a second";
            "a third";
          ] );
      ]);

  (* ---------- serve: two sessions, concurrent prompt wake ---------- *)
  let store = Session_store.create_store () in
  let serve_a =
    seed store "ses_serve_a" ~directory:"/work" ~updated:1000L
      [ ("user", "serve a first") ]
  in
  let serve_b =
    seed store "ses_serve_b" ~directory:"/work" ~updated:2000L
      [ ("user", "serve b first") ]
  in
  let serve_seen = ref [] in
  let serve_mutex = Mutex.create () in
  let threads = ref [] in
  (* Wake mock = the executor: snapshot the target history, run
     beside the caller, settle the reply on that same session. *)
  let wake session_id =
    (* history snapshot at wake time, reply settles beside caller *)
    (match Session_store.get store session_id with
     | Some session ->
         Mutex.lock serve_mutex;
         serve_seen := !serve_seen @ [ (session_id, texts session) ];
         Mutex.unlock serve_mutex
     | None -> ());
    let thread =
      Thread.create
        (fun () ->
          match Session_store.get store session_id with
          | None -> ()
          | Some session ->
              Thread.delay 0.05;
              Session.add_assistant session ("serve reply " ^ session_id))
        ()
    in
    threads := thread :: !threads
  in
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~prompt_wake:wake store
  in
  let request_of method_ path body =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
           method_ path (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let call path body =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of "POST" path body)
  in
  let response =
    call "/api/session/ses_serve_a/prompt" {|{"text":"serve a second"}|}
  in
  check "serve a prompt 200" (response.status = 200);
  let response =
    call "/api/session/ses_serve_b/prompt" {|{"text":"serve b second"}|}
  in
  check "serve b prompt 200" (response.status = 200);
  (* idempotent retry of the same prompt id must not duplicate *)
  let response =
    call "/api/session/ses_serve_a/prompt"
      {|{"id":"msg_ctx2_retry","text":"serve a third"}|}
  in
  check "serve a third 200" (response.status = 200);
  let response =
    call "/api/session/ses_serve_a/prompt"
      {|{"id":"msg_ctx2_retry","text":"serve a third"}|}
  in
  check "serve retry 200" (response.status = 200);
  check "serve prompt exactly once" (count_text serve_a "serve a third" = 1);
  (* the same message id on the other session conflicts *)
  let response =
    call "/api/session/ses_serve_b/prompt"
      {|{"id":"msg_ctx2_retry","text":"cross talk"}|}
  in
  check "serve cross id conflict" (response.status = 409);
  check "serve b no cross prompt" (count_text serve_b "cross talk" = 0);
  List.iter Thread.join !threads;
  let seen_for id =
    List.filter_map
      (fun (seen_id, history) ->
        if seen_id = id then Some history else None)
      !serve_seen
  in
  check "serve a histories"
    (List.mem [ "serve a first"; "serve a second" ] (seen_for "ses_serve_a"));
  check "serve b histories"
    (seen_for "ses_serve_b" = [ [ "serve b first"; "serve b second" ] ]);
  check "serve replies own sessions"
    (count_text serve_a "serve reply ses_serve_a" >= 1
    && count_text serve_a "serve reply ses_serve_b" = 0
    && count_text serve_b "serve reply ses_serve_b" = 1
    && count_text serve_b "serve reply ses_serve_a" = 0);

  (* ---------- ACP: new/prompt interleave, fork, attach, close ---------- *)
  let acp_seen = ref [] in
  let server_ref = ref None in
  let acp_turn ~session_id ~prompt ~emit:_ =
    (match !server_ref with
     | Some server -> (
         match Session_store.get server.Acp.store session_id with
         | Some session ->
             acp_seen := !acp_seen @ [ (session_id, texts session) ];
             Session.add_assistant session ("acp reply: " ^ prompt.Acp.text)
         | None -> failwith "ctx2: acp session missing")
     | None -> failwith "ctx2: acp server ref");
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded ~finish:"stop" ())
  in
  let server = Acp.create_server ~turn:acp_turn () in
  server_ref := Some server;
  let rpc line = Acp.handle_line server line in
  let result_of responses =
    match responses with
    | [ response ] -> Option.get (Json.find "result" response)
    | _ -> failwith "ctx2: acp response count"
  in
  let session_id_of result =
    Option.get (Option.bind (Json.find "sessionId" result) Json.as_string)
  in
  let acp_new id =
    session_id_of
      (result_of
         (rpc
            (Printf.sprintf
               {|{"jsonrpc":"2.0","id":%d,"method":"session/new","params":{"cwd":"/work","mcpServers":[]}}|}
               id)))
  in
  let acp_prompt id session_id text =
    ignore
      (result_of
         (rpc
            (Printf.sprintf
               {|{"jsonrpc":"2.0","id":%d,"method":"session/prompt","params":{"sessionId":%S,"prompt":[{"type":"text","text":%S}]}}|}
               id session_id text)))
  in
  let acp_a = acp_new 1 in
  let acp_b = acp_new 2 in
  check "acp distinct ids" (acp_a <> acp_b);
  acp_prompt 3 acp_a "acp a first";
  acp_prompt 4 acp_b "acp b first";
  acp_prompt 5 acp_a "acp a second";
  check "acp interleave histories"
    (!acp_seen
    = [
        (acp_a, [ "acp a first" ]);
        (acp_b, [ "acp b first" ]);
        (acp_a, [ "acp a first"; "acp reply: acp a first"; "acp a second" ]);
      ]);
  (* fork carries the source history, source untouched *)
  let acp_fork =
    session_id_of
      (result_of
         (rpc
            (Printf.sprintf
               {|{"jsonrpc":"2.0","id":6,"method":"session/fork","params":{"sessionId":%S,"cwd":"/work","mcpServers":[]}}|}
               acp_a)))
  in
  check "acp fork new id" (acp_fork <> acp_a);
  acp_seen := [];
  acp_prompt 7 acp_fork "fork follow";
  check "acp fork history"
    (!acp_seen
    = [
        ( acp_fork,
          [
            "acp a first";
            "acp reply: acp a first";
            "acp a second";
            "acp reply: acp a second";
            "fork follow";
          ] );
      ]);
  let acp_a_session = Option.get (Session_store.get server.Acp.store acp_a) in
  check "acp fork source untouched" (count_text acp_a_session "fork follow" = 0);
  (* attach: load/resume an existing session, then prompt it *)
  ignore
    (result_of
       (rpc
          (Printf.sprintf
             {|{"jsonrpc":"2.0","id":8,"method":"session/resume","params":{"sessionId":%S,"cwd":"/work","mcpServers":[]}}|}
             acp_b)));
  acp_seen := [];
  acp_prompt 9 acp_b "acp b second";
  check "acp resume history"
    (!acp_seen
    = [ (acp_b, [ "acp b first"; "acp reply: acp b first"; "acp b second" ]) ]);
  (* close detaches: a later prompt errors instead of running *)
  ignore
    (result_of
       (rpc
          (Printf.sprintf
             {|{"jsonrpc":"2.0","id":10,"method":"session/close","params":{"sessionId":%S}}|}
             acp_b)));
  let responses =
    rpc
      (Printf.sprintf
         {|{"jsonrpc":"2.0","id":11,"method":"session/prompt","params":{"sessionId":%S,"prompt":[{"type":"text","text":"after close"}]}}|}
         acp_b)
  in
  check "acp closed prompt errors"
    (match responses with
     | [ response ] -> Json.find "error" response <> None
     | _ -> false);

  (* ---------- import (share artifact) follow-up ---------- *)
  let source_store = Session_store.create_store () in
  let shared =
    seed source_store "ses_shared" ~directory:"/work" ~updated:3000L
      [ ("user", "shared question"); ("assistant", "shared answer") ]
  in
  let exported =
    Session_cmd.export
      { Session_cmd.session = shared; project_id = "proj-ctx"; directory = "/work" }
      ()
  in
  let store = Session_store.create_store () in
  let _other =
    seed store "ses_local" ~directory:"/work" ~updated:4000L
      [ ("user", "local question") ]
  in
  (match Session_cmd.import_into store exported with
   | Ok (Session_cmd.Imported id) -> check "import id" (id = "ses_shared")
   | _ -> failwith "ctx2: import failed");
  (match Session_cmd.import_into store exported with
   | Ok Session_cmd.Already_exists -> ()
   | _ -> failwith "ctx2: re-import not already-exists");
  let seen = ref [] in
  let outcome =
    run store seen "import reply" ~directory:"/work"
      [ "-s"; "ses_shared"; "import follow" ]
  in
  check "import follow target" (outcome.session_id = Some "ses_shared");
  check "import follow history"
    (!seen
    = [
        ( "ses_shared",
          [ "shared question"; "shared answer"; "import follow" ] );
      ]);
  (* importing message ids owned by another session is rejected *)
  let colliding =
    Session.create ~location:(loc "/work") "ses_collide"
  in
  let local = Option.get (Session_store.get store "ses_local") in
  ignore
    (Session.add_message colliding
       (List.hd (Session.history local)));
  let colliding_export =
    Session_cmd.export
      {
        Session_cmd.session = colliding;
        project_id = "proj-ctx";
        directory = "/work";
      }
      ()
  in
  (match Session_cmd.import_into store colliding_export with
   | Error _ -> ()
   | Ok _ -> failwith "ctx2: colliding import accepted");
  check "colliding session not imported"
    (Session_store.get store "ses_collide" = None);

  print_endline "test_ctx2 ok"
