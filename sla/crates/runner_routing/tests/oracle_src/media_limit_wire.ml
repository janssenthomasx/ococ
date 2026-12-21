(* Scripted Media_limit_wire. route is a deterministic key;
   bound_history default identity with sent (len,0), queue
   "bound" item "<counts>|<bytes>" overrides sent, "drop:<n>"
   also drops history head. record_failure queue item 1/0. *)
let max_media_recoveries = 4

let route ~provider_id ~model_id ~base_url =
  Rrlog.logf "call.media_limit.route provider_id=%s model_id=%s base_url=%s"
    (Rrlog.esc provider_id) (Rrlog.esc model_id) (Rrlog.esc base_url);
  provider_id ^ "/" ^ model_id ^ "@" ^ base_url

let bound_history ~session_id ~route history =
  Rrlog.logf "call.media_limit.bound_history session_id=%s route=%s len=%d"
    (Rrlog.esc session_id) (Rrlog.esc route) (List.length history);
  match Rrlog.pop "bound" with
  | Some item when Rrlog.starts_with "drop:" item ->
      let n =
        Rrlog.int_of_string_default 0 (Rrlog.drop_prefix "drop:" item)
      in
      let rec drop n = function
        | [] -> []
        | _ :: rest when n > 0 -> drop (n - 1) rest
        | items -> items
      in
      let history = drop n history in
      (history, (List.length history, 0))
  | Some item ->
      ( history,
        ( Rrlog.int_of_string_default (List.length history)
            (Rrlog.field item 0),
          Rrlog.int_of_string_default 0 (Rrlog.field item 1) ) )
  | None -> (history, (List.length history, 0))

let record_failure ~session_id ~route ~problem ~message ~sent =
  let counts, bytes = sent in
  Rrlog.logf
    "call.media_limit.record_failure session_id=%s route=%s problem=%s \
     message=%s sent=%d/%d"
    (Rrlog.esc session_id) (Rrlog.esc route) (Rrlog.esc problem)
    (Rrlog.esc message) counts bytes;
  Rrlog.pop_or "record_failure" "0" = "1"
