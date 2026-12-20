(* Shared_cache stub: only the secret fingerprint the pool key
   uses (first 16 hex chars of the SHA-256). *)

let fingerprint secret =
  String.sub (Provider_bedrock.sha256_hex secret) 0 16
