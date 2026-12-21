type limits = { max_lines : int; max_bytes : int }
type t = { limits : limits }
let make () = { limits = { max_lines=2000; max_bytes=51200 } }
