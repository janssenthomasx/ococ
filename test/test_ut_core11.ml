open Ocaml_opencode_lib

(* Ported from opencode core unit tests (read-only plain text):
   config/entry-observer.test.ts, config/session-search.test.ts,
   pty/ticket.test.ts, effect/keyed-mutex.test.ts. *)

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

(* ---------- config/entry-observer.test.ts ---------- *)

let () =
  let document shell =
    Config_observers.Document { Config.empty with shell = Some shell }
  in
  let current = ref [ document "first" ] in
  let updates = ref None in
  let reloaded = ref false in
  (* Subscribing races the first read: the entries change before
     the subscription is established. *)
  let subscribe refresh =
    current := [ document "raced" ];
    updates := Some refresh
  in
  let loaded =
    Config_observers.observe ~entries:(fun () -> !current) ~subscribe
      ~reload:(fun () -> reloaded := true)
      ()
  in
  check "entry-observer closes the startup race"
    (Config_observers.latest (fun config -> config.Config.shell)
       loaded.Config_observers.entries
    = Some "raced");
  check "entry-observer race does not reload" (not !reloaded);
  current := [ document "later" ];
  (match !updates with Some refresh -> refresh () | None -> assert false);
  check "entry-observer reloads later updates" !reloaded;
  check "entry-observer later entries win"
    (Config_observers.latest (fun config -> config.Config.shell)
       loaded.Config_observers.entries
    = Some "later")

(* ---------- config/session-search.test.ts ---------- *)

let documents on =
  [
    Config_load.Document
      {
        path = None;
        info =
          {
            Config.empty with
            extra =
              [
                ( "experimental",
                  Json.Object [ ("sqlite_fts", Json.Bool on) ] );
              ];
          };
      };
  ]

let session_search_fixture initial =
  let entries = ref initial in
  let updated = ref None in
  let flags =
    Flag_service.make ~entries:(fun () -> !entries) ~channel:"latest"
      ~getenv:(fun _ -> None)
      ~subscribe_updated:(fun refresh -> updated := Some refresh)
      ()
  in
  let publish () =
    match !updated with Some refresh -> refresh () | None -> assert false
  in
  (entries, flags, publish)

let () =
  check "session-search plugin id"
    (Flag_service.session_search_id = "opencode.config.session-search");
  (* starts the build once the location's config turns sqlite_fts on *)
  let starts = ref 0 in
  let entries, flags, publish = session_search_fixture (documents false) in
  Flag_service.start_session_search ~flags ~start:(fun () -> incr starts);
  check "session-search off at load" (!starts = 0);
  entries := documents true;
  publish ();
  check "session-search starts when turned on" (!starts = 1);
  publish ();
  check "session-search does not restart on republish" (!starts = 1);
  (* starts the build immediately when sqlite_fts is already on *)
  let starts = ref 0 in
  let _entries, flags, _publish = session_search_fixture (documents true) in
  Flag_service.start_session_search ~flags ~start:(fun () -> incr starts);
  check "session-search starts immediately when on" (!starts = 1)

(* ---------- pty/ticket.test.ts ---------- *)

let () =
  let tickets = Pty.Ticket.make () in
  let scope = Pty.Ticket.scope ~directory:"/tmp/a" "pty_1" in
  let ticket, expires_in = Pty.Ticket.issue tickets scope in
  check "ticket default ttl expires_in" (expires_in = 60);
  check "ticket consumes once" (Pty.Ticket.consume tickets scope ticket);
  check "ticket second consume fails"
    (not (Pty.Ticket.consume tickets scope ticket));
  (* rejects tickets scoped to a different request *)
  let ticket, _ = Pty.Ticket.issue tickets scope in
  check "ticket different directory rejected"
    (not
       (Pty.Ticket.consume tickets
          (Pty.Ticket.scope ~directory:"/tmp/b" "pty_1")
          ticket));
  check "ticket still consumable in scope"
    (Pty.Ticket.consume tickets scope ticket);
  (* rejects tickets after the TTL elapses *)
  let expiring = Pty.Ticket.make ~ttl_seconds:0.005 () in
  let scope = Pty.Ticket.scope "pty_2" in
  let ticket, expires_in = Pty.Ticket.issue expiring scope in
  check "ticket short ttl expires_in floors at 1" (expires_in = 1);
  Unix.sleepf 0.025;
  check "ticket expired rejected"
    (not (Pty.Ticket.consume expiring scope ticket));
  (* rejects tickets scoped to a different workspace *)
  let scope = Pty.Ticket.scope ~workspace_id:"wrk_1" "pty_3" in
  let ticket, _ = Pty.Ticket.issue tickets scope in
  check "ticket different workspace rejected"
    (not
       (Pty.Ticket.consume tickets
          (Pty.Ticket.scope ~workspace_id:"wrk_2" "pty_3")
          ticket));
  check "ticket same workspace consumed"
    (Pty.Ticket.consume tickets scope ticket);
  (* keeps PTY and client MCP targets apart *)
  let mcp_scope client : Pty.Ticket.scope =
    {
      pty_id = None;
      mcp_client = Some client;
      directory = Some "/tmp/a";
      workspace_id = None;
    }
  in
  let pty_ticket, _ =
    Pty.Ticket.issue tickets (Pty.Ticket.scope ~directory:"/tmp/a" "pty_4")
  in
  let mcp_ticket, _ = Pty.Ticket.issue tickets (mcp_scope "tui") in
  check "pty ticket rejected for mcp target"
    (not (Pty.Ticket.consume tickets (mcp_scope "tui") pty_ticket));
  check "mcp ticket rejected for other client"
    (not (Pty.Ticket.consume tickets (mcp_scope "web") mcp_ticket));
  check "mcp ticket consumed for its client"
    (Pty.Ticket.consume tickets (mcp_scope "tui") mcp_ticket)

(* ---------- effect/keyed-mutex.test.ts ---------- *)

let wait_until condition =
  let deadline = Unix.gettimeofday () +. 5. in
  while not (condition ()) do
    if Unix.gettimeofday () > deadline then failwith "wait_until timeout";
    Unix.sleepf 0.001
  done

let () =
  (* serializes effects with the same key *)
  let mutex = Keyed_mutex.make () in
  let first_started = ref false in
  let release_first = ref false in
  let second_started = ref false in
  let first =
    Thread.create
      (fun () ->
        Keyed_mutex.with_lock mutex "shared" (fun () ->
            first_started := true;
            wait_until (fun () -> !release_first)))
      ()
  in
  wait_until (fun () -> !first_started);
  let second =
    Thread.create
      (fun () ->
        Keyed_mutex.with_lock mutex "shared" (fun () ->
            second_started := true))
      ()
  in
  Unix.sleepf 0.05;
  check "keyed-mutex same key waits" (not !second_started);
  release_first := true;
  Thread.join first;
  Thread.join second;
  check "keyed-mutex second ran after release" !second_started;
  check "keyed-mutex size back to 0" (Keyed_mutex.size mutex = 0);
  (* allows different keys to proceed independently *)
  let mutex = Keyed_mutex.make () in
  let first_started = ref false in
  let release_first = ref false in
  let second_finished = ref false in
  let first =
    Thread.create
      (fun () ->
        Keyed_mutex.with_lock mutex "first" (fun () ->
            first_started := true;
            wait_until (fun () -> !release_first)))
      ()
  in
  wait_until (fun () -> !first_started);
  Keyed_mutex.with_lock mutex "second" (fun () -> second_finished := true);
  check "keyed-mutex different key proceeds" !second_finished;
  release_first := true;
  Thread.join first;
  check "keyed-mutex independent size back to 0" (Keyed_mutex.size mutex = 0);
  (* removes an interrupted waiter without dropping the holder lock *)
  let mutex = Keyed_mutex.make () in
  let first_started = ref false in
  let release_first = ref false in
  let waiter_interrupted = ref false in
  let waiter_id = ref None in
  let first =
    Thread.create
      (fun () ->
        Keyed_mutex.with_lock mutex "shared" (fun () ->
            first_started := true;
            wait_until (fun () -> !release_first)))
      ()
  in
  wait_until (fun () -> !first_started);
  let waiter =
    Thread.create
      (fun () ->
        waiter_id := Some (Thread.id (Thread.self ()));
        try Keyed_mutex.with_lock mutex "shared" (fun () -> ())
        with Keyed_mutex.Interrupted -> waiter_interrupted := true)
      ()
  in
  wait_until (fun () -> !waiter_id <> None);
  Unix.sleepf 0.05;
  let waiter_thread = match !waiter_id with Some id -> id | None -> assert false in
  check "keyed-mutex waiter cancelled"
    (Keyed_mutex.cancel_waiter mutex "shared" waiter_thread);
  Thread.join waiter;
  check "keyed-mutex waiter interrupted" !waiter_interrupted;
  check "keyed-mutex holder entry remains" (Keyed_mutex.size mutex = 1);
  release_first := true;
  Thread.join first;
  check "keyed-mutex size 0 after holder" (Keyed_mutex.size mutex = 0);
  print_endline "test_ut_core11 ok"
