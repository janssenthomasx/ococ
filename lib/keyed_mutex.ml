(* effect/keyed-mutex.ts: one lock per key; same key queues,
   different keys run independently. Entries are removed when no
   holder or waiter remains; [users] counts holders and waiters so
   an entry is not removed while a waiter will reuse it. The
   original is an Effect Semaphore per key; here threads wait on a
   condition. Interrupting a waiter (Fiber.interrupt in the
   original) is [cancel_waiter]: the waiter is removed from the
   queue without dropping the holder's lock and raises
   [Interrupted] in its own thread. *)

exception Interrupted

type entry = {
  mutable owner : int option;
  mutable queue : int list;
  mutable users : int;
}

type 'key t = {
  mutex : Mutex.t;
  condition : Condition.t;
  locks : ('key, entry) Hashtbl.t;
  mutable cancelled : ('key * int) list;
}

let make () =
  {
    mutex = Mutex.create ();
    condition = Condition.create ();
    locks = Hashtbl.create 16;
    cancelled = [];
  }

let size t =
  Mutex.lock t.mutex;
  let count = Hashtbl.length t.locks in
  Mutex.unlock t.mutex;
  count

let acquire t key =
  let self = Thread.id (Thread.self ()) in
  Mutex.lock t.mutex;
  let entry =
    match Hashtbl.find_opt t.locks key with
    | Some entry -> entry
    | None ->
        let entry = { owner = None; queue = []; users = 0 } in
        Hashtbl.replace t.locks key entry;
        entry
  in
  entry.users <- entry.users + 1;
  (match entry.owner with
  | None when entry.queue = [] -> entry.owner <- Some self
  | _ -> entry.queue <- entry.queue @ [ self ]);
  let rec wait () =
    if List.mem (key, self) t.cancelled then begin
      t.cancelled <- List.filter (fun item -> item <> (key, self)) t.cancelled;
      Mutex.unlock t.mutex;
      raise Interrupted
    end;
    match entry.owner with
    | Some owner when owner = self -> ()
    | None -> (
        match entry.queue with
        | head :: rest when head = self ->
            entry.queue <- rest;
            entry.owner <- Some self
        | _ ->
            Condition.wait t.condition t.mutex;
            wait ())
    | Some _ ->
        Condition.wait t.condition t.mutex;
        wait ()
  in
  wait ();
  Mutex.unlock t.mutex

let release t key =
  Mutex.lock t.mutex;
  (match Hashtbl.find_opt t.locks key with
  | Some entry ->
      entry.owner <- None;
      entry.users <- entry.users - 1;
      if entry.users = 0 then Hashtbl.remove t.locks key
  | None -> ());
  Condition.broadcast t.condition;
  Mutex.unlock t.mutex

(* Remove a queued waiter; the holder keeps its lock. Returns
   false when the thread is not waiting on [key]. *)
let cancel_waiter t key thread_id =
  Mutex.lock t.mutex;
  let cancelled =
    match Hashtbl.find_opt t.locks key with
    | Some entry when List.mem thread_id entry.queue ->
        entry.queue <- List.filter (fun id -> id <> thread_id) entry.queue;
        entry.users <- entry.users - 1;
        if entry.users = 0 then Hashtbl.remove t.locks key;
        t.cancelled <- (key, thread_id) :: t.cancelled;
        true
    | _ -> false
  in
  Condition.broadcast t.condition;
  Mutex.unlock t.mutex;
  cancelled

let with_lock t key f =
  acquire t key;
  match f () with
  | value ->
      release t key;
      value
  | exception exn ->
      release t key;
      raise exn
