type app_face = { tui:Tui.t }
type live = { app:app_face; awaiting:bool }
let awaiting_permission live =
  Twlog.logf "tui_live.awaiting_permission -> %s" (Twlog.bool_s live.awaiting);
  live.awaiting
