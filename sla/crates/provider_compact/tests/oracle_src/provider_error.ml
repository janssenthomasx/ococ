(* Verbatim extract of lib/provider_error.ml: http_context. *)
type http_context = { url : string; status : int; headers : (string * string) list }
