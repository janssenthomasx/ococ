(* Scripted Responses_ws.execute: queue "ws" items like the
   transport script plus terminal "fallback" / "failed:<problem>|
   <message>|<status>" / "done" (default done). *)
type outcome =
  | Done
  | Fallback
  | Failed of Provider_transport.error

let execute ~session ~name ~idle_timeout_ms ?rotate_after_ms request
    ~on_payload =
  Rrlog.logf
    "call.responses_ws.execute session=%s name=%s idle_timeout_ms=%d \
     rotate_after_ms=%s request={%s}"
    (Rrlog.esc session) (Rrlog.esc name) idle_timeout_ms
    (Rrlog.int_opt_s rotate_after_ms)
    (Provider_transport.show_request request);
  let rec go () =
    match Rrlog.pop "ws" with
    | None -> Done
    | Some "done" -> Done
    | Some "fallback" -> Fallback
    | Some item when Rrlog.starts_with "failed:" item ->
        let rest = Rrlog.drop_prefix "failed:" item in
        Failed
          (Provider_transport.make_error ~message:(Rrlog.field rest 1)
             ~problem:(Rrlog.field rest 0)
             ?status:(int_of_string_opt (Rrlog.field rest 2))
             ())
    | Some item when Rrlog.starts_with "payload:" item ->
        on_payload (Rrlog.drop_prefix "payload:" item);
        go ()
    | Some _ -> go ()
  in
  go ()
