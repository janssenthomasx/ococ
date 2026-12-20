let kitty_delete ~id =
  Twlog.logf "tui_graphics.kitty_delete id=%d" id;
  Printf.sprintf "<kitty-delete:%d>" id
