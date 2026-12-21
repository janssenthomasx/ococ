let text_width s = String.length s
let truncate width s = if String.length s <= width then s else String.sub s 0 width
let pad width s = if String.length s >= width then s else s ^ String.make (width - String.length s) ' '
