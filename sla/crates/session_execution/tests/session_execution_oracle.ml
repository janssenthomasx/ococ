(* Differential oracle for the session_execution crate: the
   same op script as session_execution_harness.sla, with thread
   B on a real second thread (handshake via Mutex/Condition).
   Thread A is the main thread. *)

let bs = function true -> "true" | false -> "false"

(* --- thread B handshake --- *)
let b_mutex = Mutex.create ()
let b_cond = Condition.create ()
let b_cmd : (string * string) option ref = ref None
let b_res : string ref = ref ""
let b_done = ref false

let b_exec (op, sid) =
  match op with
  | "begin" -> bs (Session_execution.begin_drain sid)
  | "claim" ->
      (match Session_execution.claim_drain sid with
       | Session_execution.Owned -> "Owned"
       | Session_execution.Adopted -> "Adopted"
       | Session_execution.Reentry -> "Reentry"
       | Session_execution.Busy -> "Busy")
  | "is_owner" -> bs (Session_execution.is_owner sid)
  | "await" ->
      Session_execution.await_idle sid;
      "awaited"
  | _ -> "badop"

let b_loop () =
  let rec loop () =
    Mutex.lock b_mutex;
    while !b_cmd = None && not !b_done do
      Condition.wait b_cond b_mutex
    done;
    if !b_done then Mutex.unlock b_mutex
    else begin
      let cmd = match !b_cmd with Some c -> c | None -> ("", "") in
      b_cmd := None;
      Mutex.unlock b_mutex;
      let r = b_exec cmd in
      Mutex.lock b_mutex;
      b_res := r;
      Condition.broadcast b_cond;
      Mutex.unlock b_mutex;
      loop ()
    end
  in
  loop ()

let b_call op sid =
  Mutex.lock b_mutex;
  b_res := "";
  b_cmd := Some (op, sid);
  Condition.broadcast b_cond;
  while !b_res = "" do
    Condition.wait b_cond b_mutex
  done;
  let r = !b_res in
  Mutex.unlock b_mutex;
  r

let b_call_async op sid =
  Mutex.lock b_mutex;
  b_res := "";
  b_cmd := Some (op, sid);
  Condition.broadcast b_cond;
  Mutex.unlock b_mutex

let b_wait () =
  Mutex.lock b_mutex;
  while !b_res = "" do
    Condition.wait b_cond b_mutex
  done;
  let r = !b_res in
  Mutex.unlock b_mutex;
  r

let claim_name = function
  | Session_execution.Owned -> "Owned"
  | Session_execution.Adopted -> "Adopted"
  | Session_execution.Reentry -> "Reentry"
  | Session_execution.Busy -> "Busy"

let st_line sid =
  Printf.printf "st %s active=%s intr=%s ownerA=%s ownerB=%s\n" sid
    (bs (Session_execution.is_active sid))
    (bs (Session_execution.is_interrupted sid))
    (bs (Session_execution.is_owner sid))
    (b_call "is_owner" sid)

let active_line () =
  let ids = List.sort String.compare (Session_execution.active ()) in
  Printf.printf "active=[%s]\n" (String.concat "," ids)

let hook_log : string list ref = ref []

let hook_log_line () =
  Printf.printf "hooks=[%s]\n" (String.concat "," (List.rev !hook_log))

let () =
  let _b = Thread.create b_loop () in
  Printf.printf "beginA s1=%s\n" (bs (Session_execution.begin_drain "s1"));
  st_line "s1";
  Printf.printf "beginB s1=%s\n" (b_call "begin" "s1");
  st_line "s1";
  Printf.printf "claimB s1=%s\n" (b_call "claim" "s1");
  st_line "s1";
  Printf.printf "claimB s1=%s\n" (b_call "claim" "s1");
  Printf.printf "claimA s1=%s\n" (claim_name (Session_execution.claim_drain "s1"));
  st_line "s1";
  Printf.printf "interrupt s1=%s\n" (bs (Session_execution.interrupt "s1"));
  st_line "s1";
  Session_execution.finish_drain "s1";
  print_endline "finish s1";
  st_line "s1";
  Printf.printf "interrupt s1=%s\n" (bs (Session_execution.interrupt "s1"));
  Printf.printf "claimA s2=%s\n" (claim_name (Session_execution.claim_drain "s2"));
  st_line "s2";
  Printf.printf "interrupt s2=%s\n" (bs (Session_execution.interrupt "s2"));
  Printf.printf "beginB s2=%s\n" (b_call "begin" "s2");
  st_line "s2";
  Session_execution.finish_drain "s2";
  print_endline "finish s2";
  Printf.printf "beginB s2=%s\n" (b_call "begin" "s2");
  st_line "s2";
  Printf.printf "claimA s2=%s\n" (claim_name (Session_execution.claim_drain "s2"));
  st_line "s2";
  Printf.printf "beginA s3=%s\n" (bs (Session_execution.begin_drain "s3"));
  active_line ();
  (* await_idle: B blocks on s3; A finishes it. *)
  b_call_async "await" "s3";
  Thread.delay 0.05;
  Session_execution.finish_drain "s3";
  ignore (b_wait ());
  print_endline "awaited s3";
  st_line "s3";
  Session_execution.await_idle "s9";
  print_endline "awaited s9";
  active_line ();
  Session_execution.finish_drain "s2";
  print_endline "finish s2";
  active_line ();
  (* Hooks: hook 2 raises; later hooks must still run. *)
  let mk_hook id sid =
    if id = 2 then begin
      hook_log := Printf.sprintf "%d:%s:fail" id sid :: !hook_log;
      failwith "hook boom"
    end else hook_log := Printf.sprintf "%d:%s:ok" id sid :: !hook_log
  in
  Session_execution.on_deleted (mk_hook 1);
  Session_execution.on_deleted (mk_hook 2);
  Session_execution.on_deleted (mk_hook 3);
  Session_execution.notify_deleted "sX";
  hook_log_line ();
  Session_execution.on_settle_asks (mk_hook 4);
  Session_execution.on_settle_asks (mk_hook 2);
  Session_execution.settle_asks "sY";
  hook_log_line ();
  Session_execution.notify_deleted "sZ";
  hook_log_line ();
  Mutex.lock b_mutex;
  b_done := true;
  Condition.broadcast b_cond;
  Mutex.unlock b_mutex
