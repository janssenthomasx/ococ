(* SessionExecution (core/src/session/execution.ts): which sessions
   have a turn draining right now, process-global. Session.wait
   delegates to awaitIdle: it returns only once the session's
   execution settles (immediately when already idle). The wake
   drain in cli registers here so serve/plugin waiters observe the
   same activity the original execution service reports. *)

let mutex = Mutex.create ()
let idle = Condition.create ()
let running : (string, int) Hashtbl.t = Hashtbl.create 16
let interrupted : (string, unit) Hashtbl.t = Hashtbl.create 16
let deleted_hooks : (string -> unit) list ref = ref []

(* SessionEvent.Deleted subscribers (form/permission settlement,
   transport close): registered once by the owning service. *)
let on_deleted hook = deleted_hooks := !deleted_hooks @ [ hook ]
let notify_deleted session_id =
  List.iter (fun hook -> try hook session_id with _ -> ()) !deleted_hooks

(* InteractionSettlement seam: pending form asks cancel before
   remove awaits idle, so a drain blocked on a form can end. *)
let settle_hooks : (string -> unit) list ref = ref []
let on_settle_asks hook = settle_hooks := !settle_hooks @ [ hook ]
let settle_asks session_id =
  List.iter (fun hook -> try hook session_id with _ -> ()) !settle_hooks

(* Mark a session's drain as started; false when one is already
   running (the admitted prompt coalesces into that drain). *)
let begin_drain session_id =
  Mutex.lock mutex;
  let already = Hashtbl.mem running session_id in
  if not already then begin
    Hashtbl.remove interrupted session_id;
    Hashtbl.replace running session_id (Thread.id (Thread.self ()))
  end;
  Mutex.unlock mutex;
  not already

let finish_drain session_id =
  Mutex.lock mutex;
  Hashtbl.remove running session_id;
  Hashtbl.remove interrupted session_id;
  Condition.broadcast idle;
  Mutex.unlock mutex

let is_active session_id =
  Mutex.lock mutex;
  let active = Hashtbl.mem running session_id in
  Mutex.unlock mutex;
  active

let active () =
  Mutex.lock mutex;
  let sessions = Hashtbl.fold (fun id _ acc -> id :: acc) running [] in
  Mutex.unlock mutex;
  sessions

(* execution.awaitIdle: block until no drain runs for the session. *)
let await_idle session_id =
  Mutex.lock mutex;
  while Hashtbl.mem running session_id do
    Condition.wait idle mutex
  done;
  Mutex.unlock mutex

(* execution.interrupt: mark the active drain interrupted; idle or
   unowned sessions are a no-op returning false. The drain observes
   the flag at step boundaries / blocked asks settle separately. *)
let interrupt session_id =
  Mutex.lock mutex;
  let active = Hashtbl.mem running session_id in
  if active then Hashtbl.replace interrupted session_id ();
  Mutex.unlock mutex;
  active

let is_interrupted session_id =
  Mutex.lock mutex;
  let value = Hashtbl.mem interrupted session_id in
  Mutex.unlock mutex;
  value

let is_owner session_id =
  Mutex.lock mutex;
  let value =
    Hashtbl.find_opt running session_id = Some (Thread.id (Thread.self ()))
  in
  Mutex.unlock mutex;
  value
