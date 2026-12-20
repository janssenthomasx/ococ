(* Tui_themes face stub: only ansi_to_rgba is reached by
   lib/tui_notty.ml; extracted verbatim from
   lib/tui_themes.ml lines 97-114 (T = Tui_theme there). *)

module T = Tui_theme

let ansi_to_rgba code =
  if code < 16 then
    T.of_hex
      (List.nth
         [
           "#000000"; "#800000"; "#008000"; "#808000"; "#000080"; "#800080";
           "#008080"; "#c0c0c0"; "#808080"; "#ff0000"; "#00ff00"; "#ffff00";
           "#0000ff"; "#ff00ff"; "#00ffff"; "#ffffff";
         ]
         (max 0 code))
  else if code < 232 then
    let index = code - 16 in
    let value part = if part = 0 then 0 else (part * 40) + 55 in
    T.rgb (value (index / 36)) (value (index / 6 mod 6)) (value (index mod 6))
  else if code < 256 then
    let gray = ((code - 232) * 10) + 8 in
    T.rgb gray gray gray
  else T.rgb 0 0 0
