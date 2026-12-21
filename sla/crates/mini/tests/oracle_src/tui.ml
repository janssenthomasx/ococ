(* Scripted Tui face for the mini oracle: text_width/truncate/pad
   are the verbatim lib/tui.ml bodies over the real Tui_util;
   terminal_size is scripted (the real one reads winsize/env). *)
let text_width = Tui_util.string_width

let truncate width s =
  if text_width s <= width then s else Tui_util.take_width s width

let pad width s =
  let s = truncate width s in
  s ^ String.make (max 0 (width - text_width s)) ' '

let scripted_size = ref (80, 24)
let terminal_size () = !scripted_size
