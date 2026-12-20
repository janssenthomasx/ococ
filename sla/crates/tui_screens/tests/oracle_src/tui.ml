(* Face of lib/tui.ml: verbatim text_width/truncate. *)

let text_width = Tui_util.string_width

let truncate width s =
  if text_width s <= width then s else Tui_util.take_width s width

