(* Thread face: lib/json.ml only calls Thread.yield as a
   cooperative-scheduling hint; a no-op preserves every
   observable result. Avoids linking threads.cma, whose
   interface digest conflicts with the scripted Unix face. *)

let yield () = ()
