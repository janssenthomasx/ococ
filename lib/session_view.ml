(* Session.view watermark semantics from core/test/session-view.test.ts
   (read as plain text): viewing copies the observed idle time into
   viewed without touching updated/recency; a stale watermark never
   regresses viewed; a watermark newer than idle is ignored;
   execution succeeded/failed/interrupted(user) set idle+outcome,
   interrupted(shutdown) leaves both unchanged. *)

type attention = {
  idle : int64 option;
  viewed : int64 option;
  outcome : string option;
  updated : int64;
}

let empty ~updated = { idle = None; viewed = None; outcome = None; updated }

let view attention ~idle =
  match attention.idle with
  | None -> attention
  | Some current ->
      if idle > current then attention
      else
        let viewed =
          match attention.viewed with
          | Some v when v >= idle -> Some v
          | _ -> Some idle
        in
        { attention with viewed }

let execution_succeeded attention ~now =
  { attention with idle = Some now; outcome = Some "succeeded" }

let execution_failed attention ~now =
  { attention with idle = Some now; outcome = Some "failed" }

let execution_interrupted attention ~now ~reason =
  if reason = "shutdown" then attention
  else { attention with idle = Some now; outcome = Some "interrupted" }

let unread attention =
  match (attention.idle, attention.viewed) with
  | Some idle, Some viewed -> idle > viewed
  | Some _, None -> true
  | _ -> false

(* Apply to a live Session.t (server session.view + execution
   terminal transitions share this path). *)
let apply_view (session : Session.t) ~idle =
  let attention =
    view
      {
        idle = session.Session.time_idle;
        viewed = session.Session.time_viewed;
        outcome = session.Session.outcome;
        updated = session.Session.time_updated;
      }
      ~idle
  in
  session.Session.time_viewed <- attention.viewed

(* projector.ts terminalSummary(advance): a new terminal must
   advance time_idle even within one millisecond (unread is a
   strict comparison): max(now, time_idle + 1). Interrupted
   (shutdown) leaves idle/outcome unchanged (projectIdle). *)
let apply_execution (session : Session.t) ~now ~outcome ~reason =
  let attention =
    {
      idle = session.Session.time_idle;
      viewed = session.Session.time_viewed;
      outcome = session.Session.outcome;
      updated = session.Session.time_updated;
    }
  in
  let next =
    match outcome with
    | "succeeded" -> execution_succeeded attention ~now
    | "failed" -> execution_failed attention ~now
    | _ -> execution_interrupted attention ~now ~reason
  in
  (match (next.idle, session.Session.time_idle) with
   | Some idle, Some previous when idle <= previous
       && not (outcome = "interrupted" && reason = "shutdown") ->
       session.Session.time_idle <- Some (Int64.add previous 1L)
   | _ -> session.Session.time_idle <- next.idle);
  session.Session.outcome <- next.outcome
