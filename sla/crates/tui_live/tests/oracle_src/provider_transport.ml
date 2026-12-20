(* Type subset of lib/provider_transport.ml: the error record
   fields lib/tui_live.ml reads, plus Interrupted_stream. *)

type http_context = unit

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  retryable : bool;
  scope : string option;
  timeout_ms : int option;
  headers : (string * string) list;
  body : string option;
  http : http_context option;
  cause : string option;
  delivery : string option;
  operation : string option;
}

exception Interrupted_stream
