(* Scripted stub of lib/message.ml's now_ms face used by
   session_search, mirroring the SLA SsDb now queue. *)
let now_queue : int64 Queue.t = Queue.create ()
let now_used = ref 0
let now_total = ref 0

let reset () =
  Queue.clear now_queue;
  now_used := 0;
  now_total := 0

let push_now value =
  incr now_total;
  Queue.push value now_queue

let counts () = Printf.sprintf "%d/%d" !now_used !now_total

let now_ms () =
  if Queue.is_empty now_queue then 0L
  else (
    incr now_used;
    Queue.pop now_queue)
