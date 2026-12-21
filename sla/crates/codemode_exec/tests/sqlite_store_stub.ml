type t = { path : string }
let sql_text s = "'" ^ s ^ "'"
let exec _db _sql = ()
let message_seq _db _session _message = None
let query_one _db _cols _sql = Ok None
