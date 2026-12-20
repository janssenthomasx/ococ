(* Shared rule protocol between the mcp_remote oracle driver and
   the fake curl helper. The oracle marshals a [rule list] to the
   rules file; the helper consumes responses in order, persisting
   per-rule counters in the state file. Field meanings mirror the
   SLA harness model (MrHttpRule / MrHttpResponse / MrChunkSpec in
   mcp_remote.sla). *)

type chunk = { delay_ms : int; data : string; wait_for : string }

type response = {
  chunks : chunk list;
  stderr : string;
  status_kind : int; (* 0 = exited with status_code, else signaled *)
  status_code : int;
  hang : bool;
}

type rule = {
  method_ : string;
  url : string;
  body_contains : string;
  header_contains : string;
  responses : response list;
}

let chunk ?(wait_for = "") delay_ms data = { delay_ms; data; wait_for }

let response ?(stderr = "") ?(status_kind = 0) ?(status_code = 0)
    ?(hang = false) chunks =
  { chunks; stderr; status_kind; status_code; hang }

let rule ?(body_contains = "") ?(header_contains = "") method_ url responses =
  { method_; url; body_contains; header_contains; responses }

let default_response =
  response
    [
      chunk 0
        "HTTP/1.1 500 Internal Server Error\r\ncontent-type: \
         text/plain\r\n\r\nunscripted";
    ]

let contains text needle =
  let n = String.length text and m = String.length needle in
  let rec loop i =
    i + m <= n && (String.sub text i m = needle || loop (i + 1))
  in
  m = 0 || loop 0
