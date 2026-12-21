(* Provider_error.http_context face. *)
type http_context = {
  url : string;
  status : int;
  headers : (string * string) list;
}
