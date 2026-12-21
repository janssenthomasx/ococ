let utf8_byte_prefix text max = if String.length text <= max then text else String.sub text 0 max
let codepoints s = List.init (String.length s) (fun i -> (i, Char.code s.[i]))
let decode s i = (Char.code s.[i], 1)
let truncate_file_path path width = if String.length path <= width then path else String.sub path (String.length path - width) width
let map_tail f xs = List.map f xs
let take_tail n xs = xs
let cp_width _cp = 1
let wrap_rows width text = [(0, String.length text)]
let graphemes s = List.init (String.length s) (fun i -> String.make 1 s.[i])
type file_line_range = { line_range : (int * int option) option }
let parse_file_line_range _s = { line_range = None }
let strip_file_line_range s = s
let wrap_cursor ~width:_ _text _cursor = (0, 0)
