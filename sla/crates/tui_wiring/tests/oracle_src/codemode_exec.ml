let cancel_job id =
  Twlog.logf "codemode_exec.cancel_job id=%s" (Twlog.esc id);
  Twlog.get_flag "codemode_cancel_result"
