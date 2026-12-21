(* Scripted Verbosity.default: queue "verbosity" item is the
   result ("-" for None); default None. *)
let default ~package ~model_id ~options ~settings ~variant_settings =
  Rrlog.logf
    "call.verbosity.default package=%s model_id=%s options=%s settings=%s \
     variant_settings=%s"
    (Rrlog.esc package) (Rrlog.esc model_id) (Rrlog.j_opt_s options)
    (Rrlog.j_opt_s settings) (Rrlog.j_opt_s variant_settings);
  match Rrlog.pop_or "verbosity" "-" with
  | "-" -> None
  | value -> Some value
