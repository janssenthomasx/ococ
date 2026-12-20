(* Oracle stub for lib/provider_error.ml: only the
   http_context shape Session_runner.provider_error carries. *)

type http_context = {
  url : string;
  status : int;
  headers : (string * string) list;
}
