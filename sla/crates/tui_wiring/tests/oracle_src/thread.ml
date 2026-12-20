(* Synchronous thread face: create runs the body at once;
   delay advances the scripted clock and raises Thread_done
   after the scripted delay budget (bounds the drive ticker),
   mirroring the SLA face. *)
exception Thread_done
type t = int
let delay_budget = ref 1000000
let delay secs =
  Twlog.logf "thread.delay bits=%s" (Twlog.float_bits secs);
  Unix.clock := !(Unix.clock) +. secs;
  decr delay_budget;
  if !delay_budget < 0 then raise Thread_done
let create f arg =
  Twlog.logf "thread.create";
  (try f arg with Thread_done -> ());
  Twlog.next_id "thread"
let join _ = Twlog.logf "thread.join"
let yield () = ()
