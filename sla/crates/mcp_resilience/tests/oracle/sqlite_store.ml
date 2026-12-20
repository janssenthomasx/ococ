let now_ref = ref 1700000000000
let now_ms () = Int64.of_int !now_ref
let sql_text s =
  let buf = Buffer.create (String.length s * 2 + 16) in
  Buffer.add_string buf "CAST(x'";
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) s;
  Buffer.add_string buf "' AS TEXT)";
  Buffer.contents buf
let exec_log : string list ref = ref []
let exec _db sql = exec_log := sql :: !exec_log
