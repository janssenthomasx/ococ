(* Mirror stub for lib/tui.ml: only Tui.truncate, with the
   real definition over the real lib/tui_util.ml width
   functions. *)

let truncate width s =
  if Tui_util.string_width s <= width then s else Tui_util.take_width s width
