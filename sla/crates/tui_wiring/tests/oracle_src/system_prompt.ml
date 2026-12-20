let is_git_directory dir =
  let result = Twlog.get_flag "is_git" in
  Twlog.logf "system_prompt.is_git_directory dir=%s -> %s"
    (Twlog.esc dir) (Twlog.bool_s result);
  result
