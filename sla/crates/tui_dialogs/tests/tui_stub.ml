(* Verbatim extraction of the Tui closure lib/tui_dialogs.ml
   reaches, from lib/tui.ml lines 179-182. *)
let text_width = Tui_util.string_width

let truncate width s =
  if text_width s <= width then s else Tui_util.take_width s width
