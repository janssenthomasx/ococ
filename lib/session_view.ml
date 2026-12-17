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
