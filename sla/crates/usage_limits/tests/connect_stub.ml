(* Verbatim extraction of the ConsoleAccess surface lib/usage_limits.ml
   touches, from lib/connect.ml (console_default_server at line 895,
   console_server and console_headers at lines 959-984). The full
   connect.ml closure (Auth_login, Tui_dialog, ...) is a later slice;
   Usage_limits observes only these three definitions. *)

let console_default_server = "https://opencode.ai/console"

(* ConsoleAccess.server: metadata.server or default; the retired
   console.opencode.ai host maps onto the default server. *)
let console_server metadata =
  let server =
    match List.assoc_opt "server" metadata with
    | Some (Json.String value) -> value
    | _ -> console_default_server
  in
  let legacy = "https://console.opencode.ai" in
  if
    String.length server >= String.length legacy
    && String.sub server 0 (String.length legacy) = legacy
    && (String.length server = String.length legacy
       || server.[String.length legacy] = '/')
  then
    console_default_server
    ^ String.sub server (String.length legacy)
        (String.length server - String.length legacy)
  else server

(* ConsoleAccess.headers: bearer plus x-org-id when the sign-in
   chose an organization. *)
let console_headers ~access ~metadata =
  ("authorization", "Bearer " ^ access)
  ::
  (match List.assoc_opt "orgID" metadata with
   | Some (Json.String org_id) -> [ ("x-org-id", org_id) ]
   | _ -> [])
