(* Verbatim surface ai_http_runtime reads from lib/provider_transport.ml:
   default timeout constants and the timeouts record shape. *)
let default_headers_timeout_ms = 300_000
let default_chunk_timeout_ms = 900_000

type timeouts = {
  total_ms : int option;
  headers_ms : int option;
  chunk_ms : int option;
}
