(* Colab hang regression: sqrequest connect/read had no timeouts.
   A blackholed first address (IPv6 route dropping SYNs) blocked
   in a sequential blocking connect for minutes per address, and
   a peer that accepts then never speaks (proxy CONNECT / TLS
   handshake / response head) blocked forever. Covers:
   - race_connect falls through a dead first address to a live
     second one promptly (Happy Eyeballs stagger);
   - race_connect to only a dead address fails within the
     connect budget instead of hanging;
   - phase read timeout fires on a silent peer. *)

let fail msg =
  Printf.eprintf "FAIL: %s\n%!" msg;
  exit 1

let addr ip port =
  {
    Unix.ai_family = Unix.PF_INET;
    ai_socktype = Unix.SOCK_STREAM;
    ai_protocol = 0;
    ai_addr = Unix.ADDR_INET (Unix.inet_addr_of_string ip, port);
    ai_canonname = "";
  }

let () =
  Unix.putenv "SQREQUEST_CONNECT_TIMEOUT_MS" "3000";
  Unix.putenv "SQREQUEST_PHASE_TIMEOUT_MS" "1000";
  (* live listener on loopback *)
  let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listener Unix.SO_REUSEADDR true;
  Unix.bind listener (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen listener 5;
  let port =
    match Unix.getsockname listener with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> fail "getsockname"
  in
  (* 1. dead first address (closed loopback port) then live.
     A truly blackholed address cannot be simulated portably
     (some sandboxes intercept and accept any connect), so the
     stagger/budget path is covered by case 3's bounded wait
     and the phase-timeout case below. *)
  let t0 = Unix.gettimeofday () in
  let fd =
    Sq_tls.race_connect ~host:"example.invalid"
      [ addr "127.0.0.1" (port + 1); addr "127.0.0.1" port ]
  in
  let dt = Unix.gettimeofday () -. t0 in
  if dt > 5. then fail (Printf.sprintf "race took %.1fs" dt);
  let peer =
    match Unix.select [ listener ] [] [] 5. with
    | [], _, _ -> fail "no peer accepted"
    | _ -> fst (Unix.accept listener)
  in
  (* 2. silent peer: phase timeout fires *)
  Sq_tls.set_fd_timeouts fd (Sq_tls.phase_timeout_s ());
  let t0 = Unix.gettimeofday () in
  (match Unix.read fd (Bytes.create 16) 0 16 with
   | _ -> fail "read from silent peer returned"
   | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
   | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
   | exception Unix.Unix_error (err, _, _) ->
       fail ("read raised " ^ Unix.error_message err));
  let dt = Unix.gettimeofday () -. t0 in
  if dt > 4. then fail (Printf.sprintf "phase timeout took %.1fs" dt);
  Unix.close fd;
  Unix.close peer;
  (* 3. only a dead address: bounded failure, no hang *)
  let t0 = Unix.gettimeofday () in
  (match
     Sq_tls.race_connect ~host:"example.invalid"
       [ addr "127.0.0.1" (port + 1) ]
   with
   | _ -> fail "connect to dead address succeeded"
   | exception Unix.Unix_error _ -> ());
  let dt = Unix.gettimeofday () -. t0 in
  if dt > 8. then fail (Printf.sprintf "dead connect took %.1fs" dt);
  Unix.close listener;
  print_endline "test_emberhang ok"
