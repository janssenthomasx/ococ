(* Openapi stub: scripted document/shell faces (real module decodes an
   embedded snapshot; the http_server behavior only depends on the
   option values). *)
let document : string option ref = ref None
let shell : string option ref = ref None
let document_text () = !document
let web_shell_text () = !shell
