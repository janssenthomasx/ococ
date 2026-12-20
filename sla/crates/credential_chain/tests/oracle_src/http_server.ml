(* Verbatim extract of lib/http_server.ml write_all (2067-2075). *)
let write_all fd s =
  let bytes = Bytes.of_string s in
  let rec go offset =
    if offset < Bytes.length bytes then
      let n = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      go (offset + n)
  in
  go 0

