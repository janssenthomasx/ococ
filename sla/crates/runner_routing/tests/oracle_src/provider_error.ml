type http_context = {
  url : string;
  status : int;
  headers : (string * string) list;
}

let show_http = function
  | None -> "-"
  | Some h ->
      Rrlog.esc h.url ^ ":" ^ string_of_int h.status ^ ":"
      ^ Rrlog.pairs_s h.headers
