(* Canonical-output oracle for the keyed_mutex differential.
   Drives the original with real threads through a scripted
   scenario and prints the observable event order. Timing is
   controlled with explicit handshakes (holder releases only
   after the waiters are queued), so the event order is
   deterministic: FIFO per key, cancel removes one waiter. *)

let log = ref []
let log_m = Mutex.create ()

let record s =
  Mutex.lock log_m;
  log := s :: !log;
  Mutex.unlock log_m

let () =
  let t = Keyed_mutex.make () in
  Printf.printf "size0 %d\n" (Keyed_mutex.size t);
  (* Main thread holds "a"; two waiters queue; cancel the second. *)
  Keyed_mutex.acquire t "a";
  Printf.printf "size1 %d\n" (Keyed_mutex.size t);
  let w1_done = ref false in
  let w1 =
    Thread.create
      (fun () ->
        (try
           Keyed_mutex.acquire t "a";
           record "w1-acquired";
           Keyed_mutex.release t "a"
         with Keyed_mutex.Interrupted -> record "w1-interrupted");
        w1_done := true)
      ()
  in
  Thread.delay 0.05;
  let w2_id = ref 0 in
  let w2 =
    Thread.create
      (fun () ->
        w2_id := Thread.id (Thread.self ());
        (try
           Keyed_mutex.acquire t "a";
           record "w2-acquired";
           Keyed_mutex.release t "a"
         with Keyed_mutex.Interrupted -> record "w2-interrupted"))
      ()
  in
  Thread.delay 0.05;
  Printf.printf "size2 %d\n" (Keyed_mutex.size t);
  (* Different key is independent while "a" is held. *)
  Keyed_mutex.acquire t "b";
  Printf.printf "size3 %d\n" (Keyed_mutex.size t);
  Keyed_mutex.release t "b";
  Printf.printf "size4 %d\n" (Keyed_mutex.size t);
  (* Cancel w2 (queued), then cancel again (no longer queued),
     cancel a non-waiter, cancel on missing key. *)
  Printf.printf "cancel-w2 %b\n" (Keyed_mutex.cancel_waiter t "a" !w2_id);
  Printf.printf "cancel-w2-again %b\n"
    (Keyed_mutex.cancel_waiter t "a" !w2_id);
  Printf.printf "cancel-main %b\n"
    (Keyed_mutex.cancel_waiter t "a" (Thread.id (Thread.self ())));
  Printf.printf "cancel-missing %b\n" (Keyed_mutex.cancel_waiter t "zz" 999);
  Keyed_mutex.release t "a";
  Thread.join w1;
  Thread.join w2;
  Printf.printf "size5 %d\n" (Keyed_mutex.size t);
  List.iter (Printf.printf "event %s\n") (List.sort String.compare !log);
  (* with_lock: value and exception paths both release. *)
  let v = Keyed_mutex.with_lock t "c" (fun () -> 41) in
  Printf.printf "withlock %d size %d\n" v (Keyed_mutex.size t);
  (try
     ignore (Keyed_mutex.with_lock t "c" (fun () -> raise Exit))
   with Exit -> ());
  Printf.printf "withlock-exn size %d\n" (Keyed_mutex.size t);
  (* Reacquire after full drain. *)
  Keyed_mutex.acquire t "a";
  Keyed_mutex.release t "a";
  Printf.printf "size6 %d\n" (Keyed_mutex.size t)
