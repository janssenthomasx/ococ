open Ocaml_opencode_lib

module T = Provider_transport

let check name condition =
  if not condition then failwith ("bunhost: " ^ name)

(* Mock provider: forked loopback server, fork per connection so
   concurrent pooled requests really interleave. *)
let start_server () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 32;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "getsockname"
  in
  match Unix.fork () with
  | 0 ->
      let respond fd text =
        let rec go pos =
          if pos < String.length text then
            go
              (pos
              + Unix.write_substring fd text pos (String.length text - pos))
        in
        go 0
      in
      let read_request fd =
        let buf = Buffer.create 1024 in
        let chunk = Bytes.create 4096 in
        let rec go () =
          let text = Buffer.contents buf in
          if Provider_openai.contains_ci text "\r\n\r\n" then text
          else
            let n = Unix.read fd chunk 0 (Bytes.length chunk) in
            if n = 0 then text
            else begin
              Buffer.add_subbytes buf chunk 0 n;
              go ()
            end
        in
        go ()
      in
      let sse_head =
        "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\nconnection: close\r\n\r\n"
      in
      (try
         while true do
           let fd, _ = Unix.accept sock in
           match Unix.fork () with
           | 0 ->
               Unix.close sock;
               (try
                  let request = read_request fd in
                  let param name =
                    let needle = name ^ "=" in
                    match
                      let rec find i =
                        if
                          i + String.length needle <= String.length request
                          && String.sub request i (String.length needle)
                             = needle
                        then Some (i + String.length needle)
                        else if i < String.length request then find (i + 1)
                        else None
                        in
                        find 0
                    with
                    | None -> 0
                    | Some start ->
                        let stop = ref start in
                        while
                          !stop < String.length request
                          && request.[!stop] >= '0'
                          && request.[!stop] <= '9'
                        do
                          incr stop
                        done;
                        Option.value
                          (int_of_string_opt
                             (String.sub request start (!stop - start)))
                          ~default:0
                  in
                  if Provider_openai.contains_ci request "POST /sse" then begin
                    let n = param "n" in
                    respond fd sse_head;
                    respond fd
                      (Printf.sprintf "data: {\"n\":%d,\"part\":1}\n\n" n);
                    Unix.sleepf (0.03 *. float_of_int (n mod 3 + 1));
                    respond fd
                      (Printf.sprintf "data: {\"n\":%d,\"part\":2}\n\n" n);
                    respond fd "data: [DONE]\n\n"
                  end
                  else if Provider_openai.contains_ci request "POST /fast"
                  then begin
                    respond fd sse_head;
                    respond fd "data: {\"n\":0}\n\ndata: [DONE]\n\n"
                  end
                  else if Provider_openai.contains_ci request "POST /rate"
                  then
                    respond fd
                      ("HTTP/1.1 429 Too Many Requests\r\n"
                      ^ "content-type: application/json\r\n"
                      ^ "retry-after-ms: 1234\r\nconnection: close\r\n\r\n"
                      ^ "{\"error\":{\"message\":\"slow down\",\"code\":\"rate_limit_exceeded\"}}")
                  else if Provider_openai.contains_ci request "POST /slowhead"
                  then begin
                    Unix.sleepf 1.5;
                    respond fd sse_head;
                    respond fd "data: {\"n\":99}\n\ndata: [DONE]\n\n"
                  end
                  else if Provider_openai.contains_ci request "POST /hang"
                  then begin
                    respond fd sse_head;
                    respond fd "data: {\"n\":7,\"part\":1}\n\n";
                    Unix.sleepf 5.0;
                    respond fd "data: [DONE]\n\n"
                  end
                  else
                    respond fd
                      "HTTP/1.1 404 Not Found\r\ncontent-type: application/json\r\nconnection: close\r\n\r\n{\"error\":{\"message\":\"nope\"}}"
                with _ -> ());
               Unix.close fd;
               exit 0
           | _ -> Unix.close fd
         done
       with _ -> ());
      exit 0
  | pid -> (port, pid)

let rss_kb pid =
  try
    let ic = open_in (Printf.sprintf "/proc/%d/status" pid) in
    let rec go () =
      match input_line ic with
      | line ->
          if String.length line > 6 && String.sub line 0 6 = "VmRSS:" then begin
            close_in ic;
            Scanf.sscanf (String.sub line 6 (String.length line - 6)) " %d"
              (fun n -> n)
          end
          else go ()
      | exception End_of_file ->
          close_in ic;
          0
    in
    go ()
  with _ -> 0

let () =
  let port, server_pid = start_server () in
  let url path = Printf.sprintf "http://127.0.0.1:%d%s" port path in
  let request path = T.make_request ~url:(url path) ~body:"{}" () in
  (* --- basic pooled request; host stays resident --- *)
  (match T.collect_sse (request "/sse?n=1") with
   | Ok (_, payloads) ->
       check "basic payloads"
         (payloads = [ "{\"n\":1,\"part\":1}"; "{\"n\":1,\"part\":2}" ])
   | Error (e : T.error) -> failwith ("basic: " ^ e.message));
  match T.pool_pid_for_test () with
  | None ->
      Printf.printf "test_bunhost skipped (no bun)\n%!";
      Unix.kill server_pid Sys.sigkill
  | Some host_pid ->
      (match T.collect_sse (request "/sse?n=2") with
       | Ok _ -> ()
       | Error (e : T.error) -> failwith ("second: " ^ e.message));
      check "host resident" (T.pool_pid_for_test () = Some host_pid);
      (* --- concurrent multiplexed requests stay separated --- *)
      let results = Array.make 6 None in
      let threads =
        List.init 6 (fun i ->
            Thread.create
              (fun () ->
                results.(i) <-
                  Some (T.collect_sse (request (Printf.sprintf "/sse?n=%d" i))))
              ())
      in
      List.iter Thread.join threads;
      Array.iteri
        (fun i result ->
          match result with
          | Some (Ok (_, payloads)) ->
              check
                (Printf.sprintf "concurrent %d" i)
                (payloads
                = [
                    Printf.sprintf "{\"n\":%d,\"part\":1}" i;
                    Printf.sprintf "{\"n\":%d,\"part\":2}" i;
                  ])
          | Some (Error (e : T.error)) -> failwith ("concurrent: " ^ e.message)
          | None -> failwith "concurrent missing")
        results;
      check "one host for all" (T.pool_pid_for_test () = Some host_pid);
      (* --- error status classification through the pool --- *)
      (match T.collect_sse (request "/rate") with
       | Error (e : T.error) ->
           check "429 status" (e.status = Some 429);
           check "429 retry-after" (e.retry_after_ms = Some 1234)
       | Ok _ -> failwith "429 accepted");
      (* --- headers timeout cancels, host survives --- *)
      let timed =
        T.make_request ~url:(url "/slowhead") ~body:"{}"
          ~timeouts:{ T.default_timeouts with headers_ms = Some 200 }
          ()
      in
      (match T.collect_sse timed with
       | Error (e : T.error) ->
           check "timeout scope" (e.scope = Some "headers");
           check "timeout problem" (e.problem = "timeout")
       | Ok _ -> failwith "slowhead accepted");
      check "host survives cancel" (T.pool_pid_for_test () = Some host_pid);
      (match T.collect_sse (request "/sse?n=3") with
       | Ok _ -> ()
       | Error (e : T.error) -> failwith ("after cancel: " ^ e.message));
      (* --- kill idle host: next request restarts it --- *)
      T.pool_kill_for_test ();
      Unix.sleepf 0.2;
      (match T.collect_sse (request "/sse?n=4") with
       | Ok _ -> ()
       | Error (e : T.error) -> failwith ("after idle kill: " ^ e.message));
      let host_pid2 =
        match T.pool_pid_for_test () with
        | Some pid -> pid
        | None -> failwith "host not restarted"
      in
      check "host restarted" (host_pid2 <> host_pid);
      (* --- kill mid-stream (head seen): error, then recovery --- *)
      let hang_result = ref None in
      let hang_thread =
        Thread.create
          (fun () -> hang_result := Some (T.collect_sse (request "/hang")))
          ()
      in
      Unix.sleepf 0.5;
      T.pool_kill_for_test ();
      Thread.join hang_thread;
      (match !hang_result with
       | Some (Error (e : T.error)) -> check "mid-stream kill problem" (e.problem = "network")
       | Some (Ok _) -> failwith "hang accepted after kill"
       | None -> failwith "hang missing");
      (match T.collect_sse (request "/sse?n=5") with
       | Ok _ -> ()
       | Error (e : T.error) -> failwith ("after mid-stream kill: " ^ e.message));
      (* --- kill before head: transparent one-off spawn fallback --- *)
      let slow_result = ref None in
      let slow_thread =
        Thread.create
          (fun () ->
            slow_result := Some (T.collect_sse (request "/slowhead")))
          ()
      in
      Unix.sleepf 0.3;
      T.pool_kill_for_test ();
      Thread.join slow_thread;
      (match !slow_result with
       | Some (Ok (_, payloads)) ->
           check "fallback payloads" (payloads = [ "{\"n\":99}" ])
       | Some (Error (e : T.error)) -> failwith ("fallback: " ^ e.message)
       | None -> failwith "fallback missing");
      (* --- crashing host script: fallback spawn still works --- *)
      T.pool_set_script_for_test (Some "process.exit(3);");
      Unix.sleepf 0.2;
      (match T.collect_sse (request "/sse?n=6") with
       | Ok (_, payloads) ->
           check "crash fallback payloads"
             (payloads = [ "{\"n\":6,\"part\":1}"; "{\"n\":6,\"part\":2}" ])
       | Error (e : T.error) -> failwith ("crash fallback: " ^ e.message));
      T.pool_set_script_for_test None;
      Unix.sleepf 0.2;
      (match T.collect_sse (request "/sse?n=7") with
       | Ok _ -> ()
       | Error (e : T.error) -> failwith ("pool restored: " ^ e.message));
      check "pool restored" (T.pool_pid_for_test () <> None);
      (* --- RSS: host + main far under the 1G red line --- *)
      let host_rss =
        match T.pool_pid_for_test () with Some pid -> rss_kb pid | None -> 0
      in
      let self_rss = rss_kb (Unix.getpid ()) in
      Printf.printf "bunhost RSS host=%dMB self=%dMB total=%dMB\n%!"
        (host_rss / 1024) (self_rss / 1024) ((host_rss + self_rss) / 1024);
      check "rss under 1G" (host_rss + self_rss < 1024 * 1024);
      (* --- latency: pooled vs one-off spawn --- *)
      let time_requests count =
        let started = Unix.gettimeofday () in
        for _i = 1 to count do
          match T.collect_sse (request "/fast") with
          | Ok _ -> ()
          | Error (e : T.error) -> failwith ("latency: " ^ e.message)
        done;
        (Unix.gettimeofday () -. started) *. 1000.
      in
      let pooled_ms = time_requests 10 in
      Unix.putenv "OPENCODE_BUN_HOST" "0";
      let spawn_ms = time_requests 10 in
      Unix.putenv "OPENCODE_BUN_HOST" "1";
      Printf.printf "bunhost latency 10 req pooled=%.0fms spawn=%.0fms\n%!"
        pooled_ms spawn_ms;
      check "pooled faster" (pooled_ms < spawn_ms);
      Unix.kill server_pid Sys.sigkill;
      Printf.printf "test_bunhost ok\n%!"
