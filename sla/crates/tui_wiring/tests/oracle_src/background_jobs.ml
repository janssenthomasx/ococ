let cancel_any id =
  Twlog.logf "background_jobs.cancel_any id=%s" (Twlog.esc id);
  Twlog.get_flag "bg_cancel_result"
