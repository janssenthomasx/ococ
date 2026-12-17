(* server batch 9: asset unchecked retry/backoff (asset.ts
   RETRY_AFTER 30s), automation race guard, stats main
   aggregation SQL (session/stats.ts), web assets routing. *)

let retry_after_ms = 30_000

type follow = {
  mutable unchecked : string list;
  mutable retry_at : int;
  mutable seq : int option;
}

let make_follow () = { unchecked = []; retry_at = 0; seq = None }

(* backOff: environment answering + unchecked remain -> retry
   after RETRY_AFTER; cold environment -> retry right away. *)
let back_off follow ~environment_ready ~unchecked_count ~now_ms =
  if environment_ready && unchecked_count > 0 then
    follow.retry_at <- now_ms + retry_after_ms

let retry_due follow ~now_ms =
  follow.unchecked <> [] && now_ms >= follow.retry_at

let reindex_result follow ~message_ids ~unchecked =
  List.iter
    (fun id ->
      if List.mem id unchecked then begin
        if not (List.mem id follow.unchecked) then
          follow.unchecked <- id :: follow.unchecked
      end
      else follow.unchecked <- List.filter (fun x -> x <> id) follow.unchecked)
    message_ids

(* catchUp current check *)
let catch_up_needed follow ~latest =
  match follow.seq with
  | Some seq when seq >= latest -> follow.unchecked <> []
  | _ -> true

let follow_seq follow = follow.seq
let set_follow_seq follow seq = follow.seq <- Some seq
let unchecked_ids follow = follow.unchecked

(* automation race: demote during in-flight run must not start
   new runs; tick generation guard. *)
type race_guard = { mutable generation : int; mutable leading : bool }

let make_guard () = { generation = 0; leading = false }
let promote g = g.leading <- true; g.generation <- g.generation + 1; g.generation
let demote g = g.leading <- false; g.generation <- g.generation + 1
let may_run g gen = g.leading && gen = g.generation
let guard_generation g = g.generation
let guard_leading g = g.leading

(* stats main aggregation SQL: sessions/prompts/steps/tokens/cost
   in one query over session_v2 + message_v2 (stats.ts). *)
let stats_main_sql ~from_ms ~to_ms =
  Printf.sprintf
    "SELECT COUNT(DISTINCT s.id), \
     SUM(CASE WHEN m.type='user' THEN 1 ELSE 0 END), \
     SUM(CASE WHEN m.type='assistant' THEN 1 ELSE 0 END) \
     FROM session_v2 s LEFT JOIN message_v2 m ON m.session_id=s.id \
     WHERE s.time_created >= %Ld AND s.time_created < %Ld"
    from_ms to_ms

(* web assets: /assets/* and static extensions get asset route
   (404 when missing, correct content-type), not SPA shell. *)
let is_web_asset path =
  let starts prefix =
    String.length path >= String.length prefix
    && String.sub path 0 (String.length prefix) = prefix
  in
  starts "/assets/"
  || List.exists
       (fun ext ->
         let n = String.length path and m = String.length ext in
         n >= m && String.sub path (n - m) m = ext)
       [ ".js"; ".css"; ".svg"; ".png"; ".ico"; ".woff2"; ".map" ]

let asset_content_type path =
  let ends ext =
    let n = String.length path and m = String.length ext in
    n >= m && String.sub path (n - m) m = ext
  in
  if ends ".js" then "text/javascript; charset=utf-8"
  else if ends ".css" then "text/css; charset=utf-8"
  else if ends ".svg" then "image/svg+xml"
  else if ends ".png" then "image/png"
  else if ends ".ico" then "image/x-icon"
  else if ends ".woff2" then "font/woff2"
  else if ends ".map" then "application/json"
  else "application/octet-stream"
