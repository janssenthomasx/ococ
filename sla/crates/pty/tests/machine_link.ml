(* Stub face for lib/machine_link.ml: only base64_decode is used
   by pty.ml; the original forwards to Http_server.base64_decode. *)

let base64_decode text =
  match Http_server.base64_decode text with
  | Some bytes -> Some bytes
  | None -> None
