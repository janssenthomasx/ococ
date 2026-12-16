(* Gateway URL / fingerprint helpers (core/src/plugin/provider/
   gateway.ts, read as plain text). The URL shaping itself lives in
   Provider_plugins.gateway_url; this is the unknown-input boundary
   the original exports: non-string input and non-http(s) URLs are
   undefined, and a missing/empty secret fingerprints to "". *)

let gateway_url input suffix =
  match input with
  | Some (Json.String value) -> Provider_plugins.gateway_url value suffix
  | _ -> None

let fingerprint = function
  | Some secret when secret <> "" -> Shared_cache.fingerprint secret
  | _ -> ""
