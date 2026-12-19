(* par114 serve backlog (number shared with the session Info
   wire-order line already integrated as test_par114):
   - session.shell handler async: while a shell command runs,
     other HTTP requests answer immediately and the running
     shell is visible in the message list (dual-serve vs
     original v2.5.1: message during sleep shows status
     running, list dt ~0; ours previously blocked on
     handler_mutex until the command ended).
   - stats --server payload parse: Stats_debug.stats_of_json
     round-trips stats_json.
   Explicit --server commands, export picker and root --server
   remote TUI were verified live against the original binary /
   tmux (see commit message). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par114_serve: " ^ name)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  go 0

let () =
  let stats =
    {
      Stats_debug.range_from_ms = 1000.;
      range_to_ms = 2000.;
      sessions = 3;
      subagents = 1;
      prompts = 5;
      steps = 7;
      tokens =
        {
          Stats_debug.input = 10.;
          output = 20.;
          reasoning = 1.;
          cache_read = 2.;
          cache_write = 3.;
        };
      cost = 0.5;
      tools =
        Stats_debug.Tools_detail
          ( {
              Stats_debug.t_calls = 4;
              t_succeeded = 3;
              t_failed = 1;
              t_unfinished = 0;
            },
            [
              {
                Stats_debug.name = "bash";
                calls = 4;
                succeeded = 3;
                failed = 1;
                unfinished = 0;
                duration_p50 = Some 12.;
              };
            ] );
      active_days = 2;
      streak = 1;
      activity = [ { Stats_debug.date = "2026-12-19"; steps = 7 } ];
      models =
        [
          {
            Stats_debug.provider_id = "opencode";
            model_id = "iceman-free";
            variant = None;
            steps = 7;
            tokens = Stats_debug.zero_tokens;
            cost = 0.;
          };
        ];
    }
  in
  let parsed = Stats_debug.stats_of_json (Stats_debug.stats_json stats) in
  check "stats sessions" (parsed.sessions = 3);
  check "stats steps" (parsed.steps = 7);
  check "stats tokens" (parsed.tokens.input = 10.);
  check "stats activity" (List.length parsed.activity = 1);
  check "stats models"
    (match parsed.models with
     | [ m ] -> m.model_id = "iceman-free"
     | _ -> false);
  check "stats tools"
    (match parsed.tools with
     | Stats_debug.Tools_detail (totals, [ tool ]) ->
         totals.t_calls = 4 && tool.name = "bash"
     | _ -> false);

  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:(Sys.getcwd ())
      ~project_id:"proj_1" ~version:"2.5.1" store
  in
  let bus = Server_sse.create_bus () in
  let producer = Server_events.of_context ctx bus in
  let listen_fd = Http_server.listen ~port:0 () in
  let port =
    match Unix.getsockname listen_fd with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "no port"
  in
  let stop = ref false in
  (match Unix.fork () with
   | 0 ->
       Server_events.serve_fd ~heartbeat:0.2
         ~should_stop:(fun () -> !stop)
         ~ctx producer listen_fd;
       exit 0
   | pid ->
       Unix.close listen_fd;
       let request method_ path body =
         let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
         Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
         Http_server.write_all fd
           (Printf.sprintf
              "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-type: \
               application/json\r\ncontent-length: %d\r\nconnection: \
               close\r\n\r\n%s"
              method_ path (String.length body) body);
         let buf = Buffer.create 1024 in
         let chunk = Bytes.create 4096 in
         (try
            while true do
              match Unix.read fd chunk 0 (Bytes.length chunk) with
              | 0 -> raise End_of_file
              | n -> Buffer.add_subbytes buf chunk 0 n
            done
          with End_of_file -> ());
         Unix.close fd;
         Buffer.contents buf
       in
       let created =
         request "POST" "/api/session" {|{"id":"ses_par114","title":"t"}|}
       in
       check "create" (contains created "ses_par114");
       let shell_done = ref false in
       let shell_thread =
         Thread.create
           (fun () ->
             let response =
               request "POST" "/api/session/ses_par114/shell"
                 {|{"command":"sleep 2; echo done-shell"}|}
             in
             check "shell 204" (contains response "204");
             shell_done := true)
           ()
       in
       Thread.delay 0.5;
       let started = Unix.gettimeofday () in
       let messages = request "GET" "/api/session/ses_par114/message" "" in
       let elapsed = Unix.gettimeofday () -. started in
       check "message during shell fast" (elapsed < 1.0);
       check "running shell visible" (contains messages "\"running\"");
       check "shell still running" (not !shell_done);
       Thread.join shell_thread;
       let after = request "GET" "/api/session/ses_par114/message" "" in
       check "shell exited visible" (contains after "done-shell");
       Unix.kill pid Sys.sigterm;
       ignore (Unix.waitpid [] pid));
  print_endline "test_par114_serve ok"
