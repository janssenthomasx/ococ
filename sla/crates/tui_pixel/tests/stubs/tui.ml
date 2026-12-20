(* Differential stub for lib/tui.ml: the verbatim text_width /
   truncate / pad surface the dialog modules consume (the rest of
   lib/tui.ml is session rendering, outside this closure). *)

let text_width = Tui_util.string_width

let truncate width s =
  if text_width s <= width then s else Tui_util.take_width s width

let pad width s =
  let s = truncate width s in
  s ^ String.make (max 0 (width - text_width s)) ' '
