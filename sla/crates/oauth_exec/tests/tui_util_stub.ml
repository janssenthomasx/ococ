let utf8_byte_prefix text max = if String.length text <= max then text else String.sub text 0 max
let codepoints s = List.init (String.length s) (fun i -> (i, Char.code s.[i]))
let decode s i = (Char.code s.[i], 1)
let truncate_file_path path width = if String.length path <= width then path else String.sub path (String.length path - width) width
