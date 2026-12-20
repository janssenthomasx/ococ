let key_equal a b =
  let result = a = b in
  Twlog.logf "tui_keybind.key_equal a=%s b=%s -> %s" (Twlog.esc a)
    (Twlog.esc b) (Twlog.bool_s result);
  result
