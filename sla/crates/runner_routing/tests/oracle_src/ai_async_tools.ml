(* Scripted async_enabled_for_catalog: queue "async" 1/0,
   default false. *)
let async_enabled_for_catalog ~catalog_async ~protocol_async_tools ~provider
    ~model_id ~settings =
  Rrlog.logf
    "call.ai_async.async_enabled catalog_async=%s protocol_async=%s \
     provider=%s model_id=%s settings=%s"
    (Rrlog.bool_opt_s catalog_async) (Rrlog.bool_s protocol_async_tools)
    (Rrlog.esc provider) (Rrlog.esc model_id) (Rrlog.j_opt_s settings);
  Rrlog.pop_or "async" "0" = "1"
