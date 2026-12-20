(* Stub of lib/connect.ml console-server surface for the artifact_provider oracle: verbatim. *)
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
