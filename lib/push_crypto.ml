(* push/crypto.ts: P-256 ECDH agreement with a phone, HKDF-SHA256
   secret derivation, and AES-256-GCM sealing of notification
   payloads. The EC operations go through the openssl CLI, as the
   machine identity keys do; HKDF and GCM are the in-tree
   implementations. *)

let context = "OpenCode mobile notifications v2"

type agreement = { server_key : string; secret : string }

(* HKDF-SHA256 (RFC 5869): extract with [salt], expand with [info]. *)
let hkdf_sha256 ~ikm ~salt ~info length =
  let prk = Provider_bedrock.hmac_sha256 ~key:salt ikm in
  let buf = Buffer.create length in
  let rec expand previous counter =
    if Buffer.length buf < length then begin
      let block =
        Provider_bedrock.hmac_sha256 ~key:prk
          (previous ^ info ^ String.make 1 (Char.chr counter))
      in
      Buffer.add_string buf block;
      expand block (counter + 1)
    end
  in
  expand "" 1;
  String.sub (Buffer.contents buf) 0 length

(* SubjectPublicKeyInfo prefix for an uncompressed P-256 point. *)
let p256_spki =
  Machine_link.hex_bytes "3059301306072a8648ce3d020106082a8648ce3d030107034200"

(* A fresh server keypair: the PKCS#8 DER (kept only for the derive)
   and the uncompressed public point. *)
let new_server_key () =
  match
    Machine_link.run_openssl
      [
        "genpkey";
        "-algorithm";
        "EC";
        "-pkeyopt";
        "ec_paramgen_curve:prime256v1";
        "-outform";
        "DER";
      ]
      ~stdin:""
  with
  | None -> None
  | Some der ->
      Machine_link.with_temp_file der (fun path ->
          match
            Machine_link.run_openssl
              [
                "pkey";
                "-inform";
                "DER";
                "-in";
                path;
                "-pubout";
                "-outform";
                "DER";
              ]
              ~stdin:""
          with
          | Some spki
            when String.length spki = String.length p256_spki + 65
                 && String.sub spki 0 (String.length p256_spki) = p256_spki ->
              Some
                ( der,
                  String.sub spki (String.length p256_spki) 65 )
          | _ -> None)

let compute_secret server_der phone_point =
  Machine_link.with_temp_file server_der (fun key_path ->
      Machine_link.with_temp_file (p256_spki ^ phone_point) (fun peer_path ->
          match
            Machine_link.run_openssl
              [
                "pkeyutl";
                "-derive";
                "-inkey";
                key_path;
                "-keyform";
                "DER";
                "-peerkey";
                peer_path;
                "-peerform";
                "DER";
              ]
              ~stdin:""
          with
          | Some shared when String.length shared = 32 -> Some shared
          | _ -> None))

(* Works out the key shared with a phone, or nothing when its public
   key is not a P-256 point (crypto.ts agree). [id] is the device id,
   used as the HKDF salt. *)
let agree ~phone_key ~id =
  match Machine_link.base64_decode phone_key with
  | None -> None
  | Some phone ->
      if Machine_link.base64_encode phone <> phone_key then None
      else if String.length phone <> 65 || phone.[0] <> '\004' then None
      else
        match new_server_key () with
        | None -> None
        | Some (server_der, server_point) -> (
            match compute_secret server_der phone with
            | None -> None
            | Some shared ->
                Some
                  {
                    server_key = Machine_link.base64_encode server_point;
                    secret =
                      Machine_link.base64_encode
                        (hkdf_sha256 ~ikm:shared ~salt:id ~info:context 32);
                  })

(* Encrypts a message for one phone: base64 of nonce, ciphertext and
   tag (crypto.ts seal). *)
let seal ?nonce ~secret ~id plaintext =
  match Machine_link.base64_decode secret with
  | Some key when String.length key = 32 ->
      let nonce =
        match nonce with
        | Some nonce -> nonce
        | None -> Machine_link.random_bytes 12
      in
      Some
        (Machine_link.base64_encode
           (nonce
           ^ Machine_link.aes_gcm_encrypt ~key ~nonce
               ~ad:(context ^ ":" ^ id)
               plaintext))
  | _ -> None

(* The phone side of seal, for verification: nonce, ciphertext and
   tag back to the plaintext. *)
let open_sealed ~secret ~id sealed =
  match (Machine_link.base64_decode secret, Machine_link.base64_decode sealed) with
  | Some key, Some bytes
    when String.length key = 32 && String.length bytes >= 12 + 16 ->
      let nonce = String.sub bytes 0 12 in
      let ciphertext =
        String.sub bytes 12 (String.length bytes - 12)
      in
      Machine_link.aes_gcm_decrypt ~key ~nonce ~ad:(context ^ ":" ^ id)
        ciphertext
  | _ -> None
