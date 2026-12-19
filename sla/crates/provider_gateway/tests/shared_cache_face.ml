(* Verbatim extract of lib/shared_cache.ml lines 53-54
   (fingerprint) for the provider_gateway differential oracle. *)

let fingerprint secret =
  String.sub (Provider_bedrock.sha256_hex secret) 0 16
