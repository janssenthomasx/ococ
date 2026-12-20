module Term = struct
  type t = { id:int; mouse:bool }
  let size term =
    let w = Twlog.get_counter "term_width" in
    let h = Twlog.get_counter "term_height" in
    let w = if w = 0 then 80 else w in
    let h = if h = 0 then 24 else h in
    Twlog.logf "notty_unix.term.size term=%d -> %dx%d" term.id w h;
    (w, h)
end
