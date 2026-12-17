(* SessionExecution (core/src/session/execution.ts): which sessions
   have a turn draining right now, process-global. Session.wait
   delegates to awaitIdle: it returns only once the session's
   execution settles (immediately when already idle). The wake
   drain in cli registers here so serve/plugin waiters observe the
   same activity the original execution service reports. *)

let mutex = Mutex.create ()
let idle = Condition.create ()
let running : (string, unit) Hashtbl.t = Hashtbl.create 16

(* Mark a session's drain as started; false when one is already
   running (the admitted prompt coalesces into that drain). *)
let begin_drain session_id =
  Mutex.lock mutex;
  let already = Hashtbl.mem running session_id in
  if not already then Hashtbl.replace running session_id ();
  Mutex.unlock mutex;
  not already

let finish_drain session_id =
  Mutex.lock mutex;
  Hashtbl.remove running session_id;
  Condition.broadcast idle;
  Mutex.unlock mutex

let is_active session_id =
  Mutex.lock mutex;
  let active = Hashtbl.mem running session_id in
  Mutex.unlock mutex;
  active

let active () =
  Mutex.lock mutex;
  let sessions = Hashtbl.fold (fun id () acc -> id :: acc) running [] in
  Mutex.unlock mutex;
  sessions

(* execution.awaitIdle: block until no drain runs for the session. *)
let await_idle session_id =
  Mutex.lock mutex;
  while Hashtbl.mem running session_id do
    Condition.wait idle mutex
  done;
  Mutex.unlock mutex
