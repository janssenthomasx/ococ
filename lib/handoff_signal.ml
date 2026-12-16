(* codemode/handoff-signal.ts (ServerHandoff): "this server is handing
   its Code Mode scripts to the next one". Set by the persistent PTY
   handoff endpoint whether or not a process daemon exists, so a script
   with no terminals is still saved instead of being interrupted.
   Separate from PersistentPty.handoffPrepared, which only says a daemon
   ticket was issued. *)

(* The process daemon's ticket lifetime; a Code Mode handoff lasts as
   long as the ticket it replaces. Duration.seconds(120), in ms. *)
let ttl_ms = 120_000

(* The error a Code Mode script reports when a server handoff refuses
   to start it. *)
let refused =
  "The server is restarting, so this Code Mode script was not started. \
   Run it again after the restart."

type t = { ttl : int; now : unit -> int; mutable expires_at : int }

(* Visible for tests so the clock and lifetime can be controlled. *)
let make ?ttl_ms:(ttl = ttl_ms) ?now () =
  let now =
    match now with
    | Some now -> now
    | None -> fun () -> int_of_float (Unix.gettimeofday () *. 1000.)
  in
  { ttl; now; expires_at = 0 }

(* Starts a handoff whose signal stays active until it expires or is
   cleared. *)
let begin_ t = t.expires_at <- t.now () + t.ttl
let clear t = t.expires_at <- 0
let active t = t.now () < t.expires_at
