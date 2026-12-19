(* par105: MCP retry backoff wired into lifecycle revive
   (core/src/mcp/index.ts failed/revive/ensureReady/awaitStartup,
   resilience.ts). A failed start schedules the backoff; a request
   revives only once it has passed; success clears it; a gone
   server loses its saved listing and is not retried; needs_auth
   and an answered remote refusal carry no retry. *)
open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("test_par105: " ^ name)
let now () = Int64.to_int (Sqlite_store.now_ms ())

let local command : Mcp.server_config =
  Mcp.Local
    {
      command;
      cwd = None;
      environment = None;
      disabled = None;
      codemode = None;
      timeout = None;
      protocol = None;
      pool = None;
    }

let remote url : Mcp.server_config =
  Mcp.Remote
    {
      url;
      headers = None;
      oauth = Mcp.Oauth_default;
      identity = None;
      disabled = None;
      codemode = None;
      timeout = None;
      protocol = None;
      pool = None;
    }

let registry_of servers =
  Mcp_wiring.create ~directory:"/tmp" ~version:"2.5.1"
    ~credentials:(Credential.create_store ())
    { timeout = None; servers }

let server_of registry name = Option.get (Mcp_wiring.find registry name)

let retained : Mcp_resilience.retained =
  { tools = []; instructions = Some "kept"; skills = [] }

let () =
  (* cold start: a local command that cannot spawn schedules the
     long backoff (2s, then 8s), revived only once due *)
  let registry = registry_of [ ("broken", local [ "/nonexistent/mcp-server" ]) ] in
  let server = server_of registry "broken" in
  let before = now () in
  check "cold connect fails"
    (match Mcp_wiring.connect_one registry "broken" with
     | Error _ -> true
     | Ok () -> false);
  (match server.retry with
   | Some retry ->
       check "cold failures 1" (retry.failures = 1);
       check "cold backoff 2s"
         (retry.retry_at >= before + 2_000
         && retry.retry_at <= now () + 2_000)
   | None -> failwith "test_par105: cold retry scheduled");
  (* not due: ensure_ready does not reconnect *)
  Mcp_wiring.ensure_ready registry server;
  check "not due no revive"
    (match server.retry with Some r -> r.failures = 1 | None -> false);
  (* due: ensure_ready reconnects and the backoff grows *)
  server.retry <- Some { failures = 1; retry_at = now () - 1 };
  Mcp_wiring.ensure_ready registry server;
  (match server.retry with
   | Some retry ->
       check "revived failures 2" (retry.failures = 2);
       check "cold backoff 8s" (retry.retry_at >= now () + 7_000)
   | None -> failwith "test_par105: revived retry scheduled");
  (* await_startup revives a due cold-start server (forked) *)
  server.retry <- Some { failures = 2; retry_at = now () - 1 };
  Mcp_wiring.await_startup registry;
  let deadline = Unix.gettimeofday () +. 5.0 in
  while
    (match server.retry with Some r -> r.failures = 2 | None -> false)
    && Unix.gettimeofday () < deadline
  do
    Thread.delay 0.05
  done;
  check "await_startup revived"
    (match server.retry with Some r -> r.failures = 3 | None -> false);

  (* retained tools: the short backoff (1s) instead *)
  let registry = registry_of [ ("kept", local [ "/nonexistent/mcp-server" ]) ] in
  let server = server_of registry "kept" in
  server.retained <- Some retained;
  let before = now () in
  ignore (Mcp_wiring.connect_one registry "kept");
  (match server.retry with
   | Some retry ->
       check "retained failures 1" (retry.failures = 1);
       check "retained backoff 1s"
         (retry.retry_at >= before + 1_000
         && retry.retry_at <= now () + 1_000)
   | None -> failwith "test_par105: retained retry scheduled");
  check "retained kept" (server.retained <> None);
  (* await_startup leaves retained servers to the next call *)
  server.retry <- Some { failures = 1; retry_at = now () - 1 };
  Mcp_wiring.await_startup registry;
  Thread.delay 0.3;
  check "await_startup skips retained"
    (match server.retry with Some r -> r.failures = 1 | None -> false);

  (* gone: missing refusal before ever connecting drops the saved
     listing and schedules nothing; after a remote connect the
     same refusal is a restart and keeps both *)
  let registry = registry_of [ ("web", remote "http://127.0.0.1:1/mcp") ] in
  let server = server_of registry "web" in
  server.retained <- Some retained;
  server.status <- Mcp.Failed "HTTP 404";
  Mcp_wiring.note_connect_failure registry server
    ~refusal:(Some Mcp.Refusal_missing);
  check "gone drops retained" (server.retained = None);
  check "gone no retry" (server.retry = None);
  server.retained <- Some retained;
  server.ever_connected <- true;
  Mcp_wiring.note_connect_failure registry server
    ~refusal:(Some Mcp.Refusal_missing);
  check "restart keeps retained" (server.retained <> None);
  check "restart retries" (server.retry <> None);

  (* needs_auth and an answered remote refusal carry no retry *)
  let registry = registry_of [ ("web", remote "http://127.0.0.1:1/mcp") ] in
  let server = server_of registry "web" in
  server.status <- Mcp.Needs_auth "sign in";
  Mcp_wiring.note_connect_failure registry server ~refusal:None;
  check "needs_auth no retry" (server.retry = None);
  server.status <- Mcp.Failed "HTTP 400";
  Mcp_wiring.note_connect_failure registry server
    ~refusal:(Some Mcp.Refusal_answered);
  check "answered remote no retry" (server.retry = None);
  (* an answered local refusal still cold-retries *)
  let registry = registry_of [ ("loc", local [ "/bin/false" ]) ] in
  let server = server_of registry "loc" in
  server.status <- Mcp.Failed "refused";
  Mcp_wiring.note_connect_failure registry server
    ~refusal:(Some Mcp.Refusal_answered);
  check "answered local cold retry" (server.retry <> None);

  print_endline "test_par105 ok"
