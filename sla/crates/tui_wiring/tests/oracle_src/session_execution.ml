let active : string list ref = ref []
let is_active id =
  let result = List.mem id !active in
  Twlog.logf "session_execution.is_active id=%s -> %s" (Twlog.esc id)
    (Twlog.bool_s result);
  result
let interrupt id =
  Twlog.logf "session_execution.interrupt id=%s" (Twlog.esc id);
  Twlog.get_flag "interrupt_result"
