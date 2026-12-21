(* Differential oracle for the machine_link SLA crate: runs the
   real lib/machine_link.ml and prints CASE/fact lines that the
   SLA harness mirrors exactly. *)

open Machine_link

let case name = Printf.printf "CASE %s\n%!" name
let fact k v = Printf.printf "%s=%s\n%!" k v
let facti k v = Printf.printf "%s=%d\n%!" k v
let factb k v = Printf.printf "%s=%s\n%!" k (if v then "true" else "false")

let hex s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) s;
  Buffer.contents buf

let opt_hex = function None -> "none" | Some s -> "some:" ^ hex s
let opt_str = function None -> "none" | Some s -> "some:" ^ s

let failure_name = function
  | Noise.Wrong_step -> "wrong_step"
  | Noise.Bad_message -> "bad_message"
  | Noise.Too_long -> "too_long"
  | Noise.Bad_key -> "bad_key"
  | Noise.Bad_nonce -> "bad_nonce"

let noise_show = function
  | Ok v -> "ok:" ^ hex v
  | Error f -> "err:" ^ failure_name f

let attempt f =
  try "ok:" ^ hex (f ())
  with
  | Refused -> "refused"
  | Closed -> "closed"
  | Failure m -> "failure:" ^ m
  | exn -> "exn:" ^ Printexc.to_string exn

let bytes_range n = String.init n Char.chr
let repeat c n = String.make n c

let fixed_priv byte = String.make 32 (Char.chr byte)

let pair_of byte =
  match x25519_key_pair (fixed_priv byte) with
  | Some p -> p
  | None -> failwith "pair"

(* ---- Group A: codecs + crypto ---- *)

let case_b64url () =
  case "b64url";
  let inputs = [ ""; "f"; "fo"; "foo"; "foob"; "fooba"; "foobar"; bytes_range 256 ] in
  List.iteri
    (fun i s ->
      facti (Printf.sprintf "enc%d.len" i) (String.length (base64url_encode s));
      fact (Printf.sprintf "enc%d" i) (base64url_encode s))
    inputs;
  let decs =
    [ ""; "Zg"; "Zm8"; "Zm9v"; "Zm9vYg"; "Zm9vYmE"; "Zm9vYmFy"; "Zh"; "Zg==";
      "Z g"; "Z*g"; "+/"; "-_"; "A"; "AB"; "ABC"; "ABCD"; "AB CD" ]
  in
  List.iteri
    (fun i s -> fact (Printf.sprintf "dec%d" i) (opt_hex (base64url_decode s)))
    decs

let case_b64 () =
  case "b64";
  let inputs = [ ""; "f"; "fo"; "foo"; "foob"; "fooba"; "foobar"; bytes_range 256 ] in
  List.iteri
    (fun i s -> fact (Printf.sprintf "enc%d" i) (base64_encode s))
    inputs;
  let decs =
    [ ""; "Zg=="; "Zg"; "Zm8="; "Zm9v"; "Z g\n"; "Zm9v\r\n"; "===="; "Z";
      "Zm9"; "Zm9vYg=="; "*"; "Zm9v Yg=="; "Zh" ]
  in
  List.iteri
    (fun i s -> fact (Printf.sprintf "dec%d" i) (opt_hex (base64_decode s)))
    decs

let case_sha () =
  case "sha";
  let inputs =
    [ ""; "abc"; repeat 'a' 55; repeat 'a' 56; repeat 'a' 64; repeat 'a' 119;
      repeat 'a' 120; repeat 'a' 1000; bytes_range 256 ]
  in
  List.iteri
    (fun i s -> fact (Printf.sprintf "sha256.%d" i) (hex (sha256 s)))
    inputs;
  fact "hmac1"
    (hex (hmac_sha256 ~key:"key" "The quick brown fox jumps over the lazy dog"));
  fact "hmac2" (hex (hmac_sha256 ~key:(repeat 'k' 65) "msg"));
  fact "hmac3" (hex (hmac_sha256 ~key:(repeat '\000' 32) ""));
  fact "hmac4" (hex (hmac_sha256 ~key:"" ""));
  List.iteri
    (fun i s -> fact (Printf.sprintf "sha1.%d" i) (hex (sha1 s)))
    [ ""; "abc"; repeat 'a' 1000; bytes_range 256 ];
  fact "wsaccept" (ws_accept_key "dGhlIHNhbXBsZSBub25jZQ==");
  factb "cte1" (constant_time_equal "abc" "abc");
  factb "cte2" (constant_time_equal "abc" "abd");
  factb "cte3" (constant_time_equal "abc" "abcd");
  factb "cte4" (constant_time_equal "" "");
  fact "hexbytes1" (hex (hex_bytes "00ff10ab"));
  fact "hexbytes2" (hex (hex_bytes ""));
  fact "hexbytes3" (hex (hex_bytes "0"));
  fact "hexbytes4" (hex (hex_bytes "abc"))

let case_aesgcm () =
  case "aesgcm";
  let k0 = repeat '\000' 32 and n0 = repeat '\000' 12 in
  fact "enc.empty" (hex (aes_gcm_encrypt ~key:k0 ~nonce:n0 ~ad:"" ""));
  fact "enc.zeros16" (hex (aes_gcm_encrypt ~key:k0 ~nonce:n0 ~ad:"" (repeat '\000' 16)));
  let key = hex_bytes "feffe9928665731c6d6a8f9467308308feffe9928665731c6d6a8f9467308308" in
  let nonce = hex_bytes "cafebabefacedbaddecaf888" in
  let ad = hex_bytes "feedfacedeadbeeffeedfacedeadbeefabaddad2" in
  let pt =
    hex_bytes
      "d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a721c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39"
  in
  let ct = aes_gcm_encrypt ~key ~nonce ~ad pt in
  fact "enc.nist" (hex ct);
  fact "dec.nist" (opt_hex (aes_gcm_decrypt ~key ~nonce ~ad ct));
  let flip s i =
    let b = Bytes.of_string s in
    Bytes.set b i (Char.chr (Char.code (Bytes.get b i) lxor 1));
    Bytes.to_string b
  in
  fact "dec.tamper_tag"
    (opt_hex (aes_gcm_decrypt ~key ~nonce ~ad (flip ct (String.length ct - 1))));
  fact "dec.tamper_ct" (opt_hex (aes_gcm_decrypt ~key ~nonce ~ad (flip ct 0)));
  fact "dec.tamper_ad"
    (opt_hex (aes_gcm_decrypt ~key ~nonce ~ad:(flip ad 0) ct));
  fact "dec.short" (opt_hex (aes_gcm_decrypt ~key ~nonce ~ad "123456789012345"));
  fact "dec.wrongkey"
    (opt_hex (aes_gcm_decrypt ~key:(repeat '\001' 32) ~nonce ~ad ct));
  fact "dec.emptyct"
    (opt_hex
       (aes_gcm_decrypt ~key:k0 ~nonce:n0 ~ad:""
          (aes_gcm_encrypt ~key:k0 ~nonce:n0 ~ad:"" "")))

let case_ed25519 () =
  case "ed25519";
  let seed =
    hex_bytes "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"
  in
  (match identity_of_seed seed with
   | None -> fact "id" "none"
   | Some id ->
       fact "pub" (hex id.public_key);
       (match identity_sign id "" with
        | None -> fact "sig" "none"
        | Some sig_ ->
            fact "sig" (hex sig_);
            factb "verify.ok" (identity_verify ~public_key:id.public_key "" sig_);
            factb "verify.badmsg"
              (identity_verify ~public_key:id.public_key "x" sig_);
            let bad = Bytes.of_string sig_ in
            Bytes.set bad 0 (Char.chr (Char.code (Bytes.get bad 0) lxor 1));
            factb "verify.badsig"
              (identity_verify ~public_key:id.public_key "" (Bytes.to_string bad)));
       (match identity_sign id "hello world" with
        | None -> fact "sig2" "none"
        | Some sig2 ->
            fact "sig2" (hex sig2);
            factb "verify2.ok"
              (identity_verify ~public_key:id.public_key "hello world" sig2)));
  (match identity_of_seed seed with
   | Some id ->
       let empty_sig =
         hex_bytes
           "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e065224901555fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b"
       in
       factb "verify.emptyvalid"
         (identity_verify ~public_key:id.public_key "" empty_sig)
   | None -> fact "verify.emptyvalid" "skip");
  fact "id.badlen"
    (match identity_of_seed (repeat 'a' 31) with None -> "none" | Some _ -> "some");
  factb "verify.badpublen" (identity_verify ~public_key:"short" "" (repeat 's' 64));
  factb "verify.badsiglen"
    (identity_verify ~public_key:(repeat 'p' 32) "" "short");
  (* openssl missing: empty PATH makes create_process fail *)
  let old_path = try Sys.getenv "PATH" with Not_found -> "" in
  Unix.putenv "PATH" "/nonexistent-ml-test";
  fact "id.noopenssl"
    (match identity_of_seed seed with None -> "none" | Some _ -> "some");
  (match identity_of_seed seed with
   | Some _ -> ()
   | None -> ());
  let id2 = { seed; public_key = repeat 'p' 32 } in
  fact "sign.noopenssl" (opt_hex (identity_sign id2 "m"));
  factb "verify.noopenssl"
    (identity_verify ~public_key:(repeat 'p' 32) "m" (repeat 's' 64));
  Unix.putenv "PATH" old_path

let case_x25519 () =
  case "x25519";
  let priv =
    hex_bytes "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4"
  in
  let pub =
    hex_bytes "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c"
  in
  fact "shared" (opt_hex (x25519_shared ~private_key:priv ~public_key:pub));
  (match x25519_key_pair priv with
   | None -> fact "pair" "none"
   | Some p -> fact "pair.pub" (hex p.public_key));
  fact "pair.badlen"
    (match x25519_key_pair "short" with None -> "none" | Some _ -> "some");
  fact "shared.zero"
    (opt_hex (x25519_shared ~private_key:priv ~public_key:(repeat '\000' 32)));
  fact "shared.one"
    (opt_hex
       (x25519_shared ~private_key:priv
          ~public_key:("\001" ^ repeat '\000' 31)));
  fact "shared.badlen"
    (opt_hex (x25519_shared ~private_key:"x" ~public_key:pub));
  fact "shared.badlen2"
    (opt_hex (x25519_shared ~private_key:priv ~public_key:"x"));
  let a = pair_of 7 and b = pair_of 9 in
  fact "dh.ab"
    (opt_hex (x25519_shared ~private_key:a.private_key ~public_key:b.public_key));
  fact "dh.ba"
    (opt_hex (x25519_shared ~private_key:b.private_key ~public_key:a.public_key))

let case_join () =
  case "join";
  let home = repeat '\001' 32 and secret = repeat '\002' 32 in
  let reach =
    [ Json.Object [ ("type", Json.String "url"); ("url", Json.String "https://x.example") ];
      Json.Object [ ("type", Json.String "iroh"); ("id", Json.String "abc") ];
      Json.Object [ ("type", Json.String "bogus") ];
      Json.Object [ ("type", Json.String "url") ] ]
  in
  let value = { Join.home; secret; expires = 123456; reach } in
  let encoded = Join.encode value in
  fact "encoded" encoded;
  facti "encoded_length" (Join.encoded_length ~reach ~expires:123456);
  (match Join.decode encoded with
   | None -> fact "roundtrip" "none"
   | Some v ->
       fact "rt.home" (hex v.home);
       fact "rt.secret" (hex v.secret);
       facti "rt.expires" v.expires;
       facti "rt.reach.len" (List.length v.reach);
       fact "rt.reach" (Json.to_string (Json.Array v.reach)));
  let show name text =
    fact name (match Join.decode text with None -> "none" | Some _ -> "some")
  in
  show "bad.prefix" "xxjoin_abc";
  show "bad.short" "ocjoin";
  show "bad.long" ("ocjoin_" ^ repeat 'A' 5000);
  show "bad.b64" "ocjoin_*";
  show "bad.json" ("ocjoin_" ^ base64url_encode "not json");
  let wire v home secret expires reach =
    "ocjoin_"
    ^ base64url_encode
        (Json.to_string
           (Json.Object
              [ ("v", Json.Number v); ("home", Json.String home);
                ("secret", Json.String secret);
                ("expires", Json.Number expires); ("reach", reach) ]))
  in
  let h32 = base64url_encode home and s32 = base64url_encode secret in
  show "bad.v2" (wire "2" h32 s32 "10" (Json.Array []));
  show "bad.home31" (wire "1" (base64url_encode (repeat '\001' 31)) s32 "10" (Json.Array []));
  show "bad.expneg" (wire "1" h32 s32 "-1" (Json.Array []));
  show "bad.expbig" (wire "1" h32 s32 "9007199254740993" (Json.Array []));
  show "bad.reach" (wire "1" h32 s32 "10" (Json.Object []));
  show "bad.homenonstr"
    ("ocjoin_"
    ^ base64url_encode
        (Json.to_string
           (Json.Object
              [ ("v", Json.Number "1"); ("home", Json.Number "5");
                ("secret", Json.String s32); ("expires", Json.Number "10");
                ("reach", Json.Array []) ])));
  (* non-canonical base64url: flip a trailing-bit-only char *)
  let good = Join.encode value in
  let body = String.sub good 7 (String.length good - 7) in
  (match base64url_decode body with
   | None -> fact "noncanon" "skip"
   | Some bytes ->
       let enc = base64url_encode bytes in
       let last = enc.[String.length enc - 1] in
       let idx = String.index b64url_alphabet last in
       let flipped =
         String.sub enc 0 (String.length enc - 1)
         ^ String.make 1 b64url_alphabet.[idx lxor 1]
       in
       if base64url_decode flipped = Some bytes then
         show "noncanon" ("ocjoin_" ^ flipped)
       else fact "noncanon" "skip")

let case_uuid_int () =
  case "uuid_int";
  let u = uuid () in
  facti "uuid.len" (String.length u);
  factb "uuid.dashes"
    (u.[8] = '-' && u.[13] = '-' && u.[18] = '-' && u.[23] = '-');
  fact "uuid.version" (String.make 1 u.[14]);
  factb "uuid.variant"
    (u.[19] = '8' || u.[19] = '9' || u.[19] = 'a' || u.[19] = 'b');
  let ints =
    [ "42"; "-0"; "0"; "9007199254740991"; "9007199254740992";
      "9007199254740993"; "1e3"; "3.5"; "-7"; "1E2"; "0.5e1"; "123456789012345678" ]
  in
  List.iteri
    (fun i s ->
      fact (Printf.sprintf "asint%d" i)
        (match Json.as_int (Json.Number s) with
         | None -> "none"
         | Some n -> string_of_int n))
    ints;
  fact "asint.str"
    (match Json.as_int (Json.String "42") with None -> "none" | Some n -> string_of_int n);
  let j = Json.Object [ ("n", Json.Number "5"); ("s", Json.String "x") ] in
  fact "intfield.n"
    (match int_field j "n" with None -> "none" | Some n -> string_of_int n);
  fact "intfield.s"
    (match int_field j "s" with None -> "none" | Some n -> string_of_int n);
  fact "intfield.missing"
    (match int_field j "zz" with None -> "none" | Some n -> string_of_int n);
  fact "range.in"
    (match int_in_range (Json.Number "5") "x" 0 10 with
     | None -> "none" | Some n -> string_of_int n);
  fact "range.out"
    (match int_in_range (Json.Object [ ("x", Json.Number "50") ]) "x" 0 10 with
     | None -> "none" | Some n -> string_of_int n);
  fact "range.obj"
    (match int_in_range (Json.Object [ ("x", Json.Number "5") ]) "x" 0 10 with
     | None -> "none" | Some n -> string_of_int n)

(* ---- Group B: Noise, frames, link handshake, hello ---- *)

let case_noise_cipher () =
  case "noise_cipher";
  let key = repeat '\011' 32 in
  let st = Noise.cipher_state (Some key) in
  let c1 = Noise.cipher_encrypt st "ad" "hello" in
  fact "enc1" (noise_show c1);
  facti "nonce1" (Int64.to_int st.Noise.nonce);
  let c2 = Noise.cipher_encrypt st "ad" "hello" in
  fact "enc2" (noise_show c2);
  factb "enc.diff" (c1 <> c2);
  let dst = Noise.cipher_state (Some key) in
  (match c1 with
   | Ok ct ->
       fact "dec1" (noise_show (Noise.cipher_decrypt dst "ad" ct));
       fact "dec.wrongad" (noise_show (Noise.cipher_decrypt dst "zz" ct));
       factb "failed.latch" dst.Noise.failed;
       facti "nonce.afterfail" (Int64.to_int dst.Noise.nonce);
       fact "dec.afterfail" (noise_show (Noise.cipher_decrypt dst "ad" ct));
       fact "enc.afterfail" (noise_show (Noise.cipher_encrypt dst "ad" "x"))
   | Error _ -> fact "dec1" "skip");
  (* Too_long burns the nonce and latches failed *)
  let st2 = Noise.cipher_state (Some key) in
  fact "toolong.enc"
    (noise_show (Noise.cipher_encrypt st2 "" (repeat 'a' 65520)));
  facti "toolong.nonce" (Int64.to_int st2.Noise.nonce);
  factb "toolong.failed" st2.Noise.failed;
  fact "toolong.next" (noise_show (Noise.cipher_encrypt st2 "" "x"));
  let st3 = Noise.cipher_state (Some key) in
  fact "toolong.dec"
    (noise_show (Noise.cipher_decrypt st3 "" (repeat 'a' 65536)));
  facti "toolong.dec.nonce" (Int64.to_int st3.Noise.nonce);
  (* boundary: 65519 + 16 = 65535 ok *)
  let st4 = Noise.cipher_state (Some key) in
  (match Noise.cipher_encrypt st4 "" (repeat 'a' 65519) with
   | Ok ct -> facti "boundary.len" (String.length ct)
   | Error f -> fact "boundary.len" ("err:" ^ failure_name f));
  (* no-key passthrough *)
  let st5 = Noise.cipher_state None in
  fact "nokey.enc" (noise_show (Noise.cipher_encrypt st5 "ad" "plain"));
  fact "nokey.dec" (noise_show (Noise.cipher_decrypt st5 "ad" "plain"));
  facti "nokey.nonce" (Int64.to_int st5.Noise.nonce);
  (* nonce = Int64.min_int -> Wrong_step *)
  let st6 = Noise.cipher_state (Some key) in
  st6.Noise.nonce <- Int64.min_int;
  fact "minnonce.enc" (noise_show (Noise.cipher_encrypt st6 "" "x"));
  fact "minnonce.dec" (noise_show (Noise.cipher_decrypt st6 "" "x"));
  (* rekey changes key deterministically *)
  let st7 = Noise.cipher_state (Some key) in
  Noise.cipher_rekey st7;
  (match st7.Noise.key with
   | Some k -> fact "rekey.key" (hex k)
   | None -> fact "rekey.key" "none");
  let st8 = Noise.cipher_state None in
  Noise.cipher_rekey st8;
  fact "rekey.nokey" (match st8.Noise.key with Some _ -> "some" | None -> "none")

let case_noise_snapshot () =
  case "noise_snapshot";
  let t =
    { Noise.send_state = Noise.cipher_state (Some (repeat '\001' 32));
      receive_state = Noise.cipher_state (Some (repeat '\002' 32)) }
  in
  let ct = Noise.transport_encrypt t "ping" in
  fact "enc" (noise_show ct);
  (match Noise.transport_snapshot t with
   | Error f -> fact "snap" ("err:" ^ failure_name f)
   | Ok snap ->
       fact "snap.sendkey" (hex snap.Noise.send_key);
       facti "snap.sendnonce" (Int64.to_int snap.Noise.send_nonce);
       fact "snap.recvkey" (hex snap.Noise.receive_key);
       facti "snap.recvnonce" (Int64.to_int snap.Noise.receive_nonce);
       (match Noise.restore_transport snap with
        | Error f -> fact "restore" ("err:" ^ failure_name f)
        | Ok t2 -> (
            fact "restore.enc" (noise_show (Noise.transport_encrypt t2 "pong"));
            match ct with
            | Ok c ->
                let t3 =
                  { Noise.send_state = Noise.cipher_state (Some (repeat '\002' 32));
                    receive_state = Noise.cipher_state (Some (repeat '\001' 32)) }
                in
                fact "cross.dec" (noise_show (Noise.transport_decrypt t3 c))
            | Error _ -> fact "cross.dec" "skip")));
  (* snapshot after failure *)
  let t4 =
    { Noise.send_state = Noise.cipher_state (Some (repeat '\001' 32));
      receive_state = Noise.cipher_state (Some (repeat '\002' 32)) }
  in
  ignore (Noise.transport_decrypt t4 "garbagegarbagegarbage");
  fact "snap.failed"
    (match Noise.transport_snapshot t4 with
     | Error f -> "err:" ^ failure_name f
     | Ok _ -> "ok");
  (* snapshot with no key *)
  let t5 =
    { Noise.send_state = Noise.cipher_state None;
      receive_state = Noise.cipher_state (Some (repeat '\002' 32)) }
  in
  fact "snap.nokey"
    (match Noise.transport_snapshot t5 with
     | Error f -> "err:" ^ failure_name f
     | Ok _ -> "ok");
  (* snapshot with negative nonce *)
  let t6 =
    { Noise.send_state = Noise.cipher_state (Some (repeat '\001' 32));
      receive_state = Noise.cipher_state (Some (repeat '\002' 32)) }
  in
  t6.Noise.send_state.Noise.nonce <- -1L;
  fact "snap.negnonce"
    (match Noise.transport_snapshot t6 with
     | Error f -> "err:" ^ failure_name f
     | Ok _ -> "ok");
  (* restore rejections *)
  let bad_key =
    { Noise.send_key = "short"; send_nonce = 0L;
      receive_key = repeat '\002' 32; receive_nonce = 0L }
  in
  fact "restore.badkey"
    (match Noise.restore_transport bad_key with
     | Error f -> "err:" ^ failure_name f
     | Ok _ -> "ok");
  let bad_nonce =
    { Noise.send_key = repeat '\001' 32; send_nonce = -5L;
      receive_key = repeat '\002' 32; receive_nonce = 0L }
  in
  fact "restore.badnonce"
    (match Noise.restore_transport bad_nonce with
     | Error f -> "err:" ^ failure_name f
     | Ok _ -> "ok")

let mk_hs ~initiator ~static ~ephemeral =
  Noise.handshake_create ~initiator ~prologue ~static ~ephemeral ()

let case_noise_handshake () =
  case "noise_handshake";
  let si = pair_of 11 and ei = pair_of 12 and sr = pair_of 13 and er = pair_of 14 in
  (match (mk_hs ~initiator:true ~static:si ~ephemeral:ei, mk_hs ~initiator:false ~static:sr ~ephemeral:er) with
   | Ok hi, Ok hr ->
       let m1 = Noise.write hi "payload1" in
       fact "m1" (noise_show m1);
       (match m1 with
        | Ok m1 ->
            fact "r1" (noise_show (Noise.read hr m1));
            let m2 = Noise.write hr "payload2" in
            fact "m2" (noise_show m2);
            (match m2 with
             | Ok m2 ->
                 fact "r2" (noise_show (Noise.read hi m2));
                 let m3 = Noise.write hi "payload3" in
                 fact "m3" (noise_show m3);
                 (match m3 with
                  | Ok m3 ->
                      fact "r3" (noise_show (Noise.read hr m3));
                      fact "remote_i" (opt_hex (Noise.remote_static hi));
                      fact "remote_r" (opt_hex (Noise.remote_static hr));
                      fact "hash_i" (opt_hex (Noise.hash hi));
                      fact "hash_r" (opt_hex (Noise.hash hr));
                      factb "hash.eq" (Noise.hash hi = Noise.hash hr);
                      (match (Noise.split hi, Noise.split hr) with
                       | Ok ti, Ok tr ->
                           let ct = Noise.transport_encrypt ti "ping" in
                           fact "t.enc" (noise_show ct);
                           (match ct with
                            | Ok c ->
                                fact "t.dec" (noise_show (Noise.transport_decrypt tr c));
                                let ct2 = Noise.transport_encrypt tr "pong" in
                                fact "t.enc2" (noise_show ct2);
                                (match ct2 with
                                 | Ok c2 ->
                                     fact "t.dec2"
                                       (noise_show (Noise.transport_decrypt ti c2))
                                 | Error _ -> fact "t.dec2" "skip")
                            | Error _ -> fact "t.dec" "skip");
                           fact "split.twice"
                             (match Noise.split hi with
                              | Error f -> "err:" ^ failure_name f
                              | Ok _ -> "ok")
                       | _ -> fact "split" "err")
                  | Error _ -> fact "r3" "skip")
             | Error _ -> fact "r2" "skip")
        | Error _ -> fact "r1" "skip")
   | _ -> fact "create" "err");
  (* failure matrix *)
  (match mk_hs ~initiator:true ~static:si ~ephemeral:ei with
   | Ok h ->
       ignore (Noise.write h "x");
       fact "fail.write_twice" (noise_show (Noise.write h "y"));
       fact "fail.after" (noise_show (Noise.read h (repeat '\000' 32)));
       fact "fail.remote" (opt_hex (Noise.remote_static h));
       fact "fail.hash" (opt_hex (Noise.hash h));
       fact "fail.split"
         (match Noise.split h with Error f -> "err:" ^ failure_name f | Ok _ -> "ok")
   | Error _ -> fact "fail.write_twice" "skip");
  (match mk_hs ~initiator:false ~static:sr ~ephemeral:er with
   | Ok h ->
       fact "fail.read_short" (noise_show (Noise.read h (repeat '\000' 10)));
       fact "fail.read_after" (noise_show (Noise.read h (repeat '\000' 32)))
   | Error _ -> fact "fail.read_short" "skip");
  (match mk_hs ~initiator:false ~static:sr ~ephemeral:er with
   | Ok h ->
       fact "fail.read_zeros32" (noise_show (Noise.read h (repeat '\000' 32)));
       fact "fail.write_after_zeros" (noise_show (Noise.write h "p"))
   | Error _ -> fact "fail.read_zeros32" "skip");
  (match mk_hs ~initiator:false ~static:sr ~ephemeral:er with
   | Ok h ->
       fact "fail.read_oversize" (noise_show (Noise.read h (repeat 'a' 65536)))
   | Error _ -> fact "fail.read_oversize" "skip");
  (match mk_hs ~initiator:true ~static:si ~ephemeral:ei with
   | Ok h ->
       fact "fail.split_early"
         (match Noise.split h with Error f -> "err:" ^ failure_name f | Ok _ -> "ok");
       fact "fail.read_first" (noise_show (Noise.read h (repeat '\000' 32)))
   | Error _ -> fact "fail.split_early" "skip");
  let bad_static = { public_key = "short"; private_key = fixed_priv 1 } in
  fact "create.badstatic"
    (match Noise.handshake_create ~initiator:true ~prologue ~static:bad_static () with
     | Error f -> "err:" ^ failure_name f
     | Ok _ -> "ok");
  let bad_eph = { public_key = fixed_priv 1; private_key = "x" } in
  fact "create.badeph"
    (match
       Noise.handshake_create ~initiator:true ~prologue ~static:si
         ~ephemeral:bad_eph ()
     with
     | Error f -> "err:" ^ failure_name f
     | Ok _ -> "ok");
  (* write payload too long for step 3: payload 65500 -> message > max *)
  (match (mk_hs ~initiator:true ~static:si ~ephemeral:ei, mk_hs ~initiator:false ~static:sr ~ephemeral:er) with
   | Ok hi, Ok hr ->
       let m1 = Noise.write hi "" in
       (match m1 with
        | Ok m1 ->
            ignore (Noise.read hr m1);
            let m2 = Noise.write hr "" in
            (match m2 with
             | Ok m2 ->
                 ignore (Noise.read hi m2);
                 fact "fail.write_toolong"
                   (noise_show (Noise.write hi (repeat 'a' 65500)))
             | Error _ -> fact "fail.write_toolong" "skip")
        | Error _ -> fact "fail.write_toolong" "skip")
   | _ -> fact "fail.write_toolong" "skip")

(* in-memory carrier pair for frame/link cases: blocking
   channels with message boundaries and EOF flags *)
type chan = {
  q : string Queue.t;
  m : Mutex.t;
  c : Condition.t;
  eof : bool ref;
}

let chan_make () =
  { q = Queue.create (); m = Mutex.create (); c = Condition.create ();
    eof = ref false }

let chan_push ch s =
  Mutex.lock ch.m;
  Queue.push s ch.q;
  Condition.signal ch.c;
  Mutex.unlock ch.m

let chan_pop ch =
  Mutex.lock ch.m;
  while Queue.is_empty ch.q && not !(ch.eof) do
    Condition.wait ch.c ch.m
  done;
  let r = if Queue.is_empty ch.q then None else Some (Queue.pop ch.q) in
  Mutex.unlock ch.m;
  r

let chan_try_pop ch =
  Mutex.lock ch.m;
  let r = if Queue.is_empty ch.q then None else Some (Queue.pop ch.q) in
  Mutex.unlock ch.m;
  r

let chan_len ch =
  Mutex.lock ch.m;
  let n = Queue.length ch.q in
  Mutex.unlock ch.m;
  n

let chan_close ch =
  Mutex.lock ch.m;
  ch.eof := true;
  Condition.broadcast ch.c;
  Mutex.unlock ch.m

let carrier_pair () =
  let ab = chan_make () and ba = chan_make () in
  let ca =
    { send = chan_push ab; receive = (fun () -> chan_pop ba); describe = None }
  in
  let cb =
    { send = chan_push ba; receive = (fun () -> chan_pop ab); describe = None }
  in
  (ca, cb, ab, ba)

let transport_pair () =
  let si = pair_of 21 and ei = pair_of 22 and sr = pair_of 23 and er = pair_of 24 in
  match (mk_hs ~initiator:true ~static:si ~ephemeral:ei, mk_hs ~initiator:false ~static:sr ~ephemeral:er) with
  | Ok hi, Ok hr -> (
      match Noise.write hi "" with
      | Ok m1 -> (
          ignore (Noise.read hr m1);
          match Noise.write hr "" with
          | Ok m2 -> (
              ignore (Noise.read hi m2);
              match Noise.write hi "" with
              | Ok m3 -> (
                  ignore (Noise.read hr m3);
                  match (Noise.split hi, Noise.split hr) with
                  | Ok ti, Ok tr -> (ti, tr)
                  | _ -> failwith "split")
              | Error _ -> failwith "m3")
          | Error _ -> failwith "m2")
      | Error _ -> failwith "m1")
  | _ -> failwith "create"

let case_frames () =
  case "frames";
  let ca, cb, ab, _ba = carrier_pair () in
  let ti, tr = transport_pair () in
  let cia = make_ciphers ~interval:3 ti in
  let cib = make_ciphers ~interval:3 tr in
  fact "write.hello" (attempt (fun () -> write_frames ca cia "hello"; ""));
  facti "sent.count" (chan_len ab);
  fact "read.hello" (attempt (fun () -> read_frames cb cib));
  fact "write.empty" (attempt (fun () -> write_frames ca cia ""; ""));
  fact "read.empty" (attempt (fun () -> read_frames cb cib));
  let big = String.init 131100 (fun i -> Char.chr (i mod 251)) in
  fact "write.big" (attempt (fun () -> write_frames ca cia big; ""));
  facti "big.frames" (chan_len ab);
  (match (try Ok (read_frames cb cib) with exn -> Error exn) with
   | Ok msg ->
       facti "big.len" (String.length msg);
       fact "big.sha" (hex (sha256 msg));
       factb "big.eq" (msg = big)
   | Error _ -> fact "big.len" "err");
  (* EOF before any frame -> Closed *)
  chan_close ab;
  fact "read.eof" (attempt (fun () -> read_frames cb cib));
  (* EOF mid-message -> Closed: keep only the continuation frame *)
  let ca2, cb2, ab2, _ = carrier_pair () in
  let ti2, tr2 = transport_pair () in
  let cia2 = make_ciphers ti2 and cib2 = make_ciphers tr2 in
  ignore (attempt (fun () -> write_frames ca2 cia2 (repeat 'x' 70000); ""));
  let f1 = match chan_try_pop ab2 with Some f -> f | None -> "" in
  ignore (chan_try_pop ab2);
  chan_push ab2 f1;
  chan_close ab2;
  fact "read.eof_mid" (attempt (fun () -> read_frames cb2 cib2));
  (* corrupted frame -> Refused *)
  let ca3, cb3, ab3, _ = carrier_pair () in
  let ti3, tr3 = transport_pair () in
  let cia3 = make_ciphers ti3 and cib3 = make_ciphers tr3 in
  ignore (attempt (fun () -> write_frames ca3 cia3 "hello"; ""));
  let frame = match chan_try_pop ab3 with Some f -> f | None -> "" in
  let bad = Bytes.of_string frame in
  Bytes.set bad 0 (Char.chr (Char.code (Bytes.get bad 0) lxor 1));
  chan_push ab3 (Bytes.to_string bad);
  fact "read.corrupt" (attempt (fun () -> read_frames cb3 cib3));
  (* bad tag: encrypt a frame with tag 7 directly *)
  let _ca4, cb4, ab4, _ = carrier_pair () in
  let ti4, tr4 = transport_pair () in
  let cia4 = make_ciphers ti4 and cib4 = make_ciphers tr4 in
  (match cipher_encrypt cia4 "\007abc" with
   | Ok ct -> chan_push ab4 ct
   | Error _ -> ());
  fact "read.badtag" (attempt (fun () -> read_frames cb4 cib4));
  (* continuation tag with wrong length -> Refused *)
  let _ca5, cb5, ab5, _ = carrier_pair () in
  let ti5, tr5 = transport_pair () in
  let cia5 = make_ciphers ti5 and cib5 = make_ciphers tr5 in
  (match cipher_encrypt cia5 "\001short" with
   | Ok ct -> chan_push ab5 ct
   | Error _ -> ());
  fact "read.badcont" (attempt (fun () -> read_frames cb5 cib5));
  (* empty frame -> Refused *)
  let _ca6, cb6, ab6, _ = carrier_pair () in
  let ti6, tr6 = transport_pair () in
  let cia6 = make_ciphers ti6 and cib6 = make_ciphers tr6 in
  (match cipher_encrypt cia6 "" with Ok ct -> chan_push ab6 ct | Error _ -> ());
  fact "read.emptyframe" (attempt (fun () -> read_frames cb6 cib6));
  factb "continues.1" (frame_continues "\001x");
  factb "continues.0" (frame_continues "\000x");
  factb "continues.empty" (frame_continues "");
  (* oversize write -> Refused *)
  fact "write.oversize"
    (attempt (fun () -> write_frames ca cia (String.make (max_message + 1) 'a'); ""));
  (* receive_exact *)
  let ca7, cb7, ab7, _ = carrier_pair () in
  ca7.send "abcd";
  fact "recv_exact.ok" (attempt (fun () -> receive_exact cb7 4));
  ca7.send "abc";
  fact "recv_exact.short" (attempt (fun () -> receive_exact cb7 4));
  chan_close ab7;
  fact "recv_exact.none" (attempt (fun () -> receive_exact cb7 4))

let case_link () =
  case "link";
  let home_id =
    match identity_of_seed (fixed_priv 31) with Some i -> i | None -> failwith "home"
  in
  let worker_id =
    match identity_of_seed (fixed_priv 32) with Some i -> i | None -> failwith "worker"
  in
  let run_pair ~authenticate ~home ~secret ~machine =
    let ca, cb, ab, ba = carrier_pair () in
    let accept_result = ref None in
    let th =
      Thread.create
        (fun () ->
          accept_result :=
            Some
              (try
                 let m, k, c =
                   accept_handshake ca ~identity:home_id ~authenticate
                     ~static:(pair_of 33) ~ephemeral:(pair_of 34) ()
                 in
                 Ok (m, k, c)
               with exn -> Error exn);
          chan_close ab)
        ()
    in
    let dial_result =
      try
        let w, c =
          dial_handshake cb ~home ~identity:worker_id ?secret
            ~static:(pair_of 35) ~ephemeral:(pair_of 36) ()
        in
        Ok (w, c)
      with exn -> Error exn
    in
    chan_close ba;
    Thread.join th;
    (dial_result, !accept_result, machine)
  in
  let auth_ok ~key ~has_secret ~secret:_ =
    ignore (key, has_secret);
    Some "worker-one"
  in
  let dial_r, accept_r, _ =
    run_pair ~authenticate:auth_ok ~home:home_id.public_key ~secret:None
      ~machine:"worker-one"
  in
  (match dial_r with
   | Ok (welcome, ciphers) ->
       fact "dial.welcome" welcome;
       (match accept_r with
        | Some (Ok (m, k, ciphers2)) ->
            fact "accept.machine" m;
            fact "accept.key" (hex k);
            factb "accept.keyeq" (k = worker_id.public_key);
            (* traffic both ways *)
            (match cipher_encrypt ciphers "from-worker" with
             | Ok ct ->
                 fact "traffic.w2h"
                   (match cipher_decrypt ciphers2 ct with
                    | Ok pt -> pt
                    | Error f -> "err:" ^ failure_name f)
             | Error f -> fact "traffic.w2h" ("err:" ^ failure_name f));
            (match cipher_encrypt ciphers2 "from-home" with
             | Ok ct ->
                 fact "traffic.h2w"
                   (match cipher_decrypt ciphers ct with
                    | Ok pt -> pt
                    | Error f -> "err:" ^ failure_name f)
             | Error f -> fact "traffic.h2w" ("err:" ^ failure_name f))
        | _ -> fact "accept.machine" "err")
   | Error Refused -> fact "dial.welcome" "refused"
   | Error exn -> fact "dial.welcome" ("exn:" ^ Printexc.to_string exn));
  (* with secret, authenticate sees it *)
  let seen = ref "" in
  let auth_secret ~key:_ ~has_secret ~secret =
    seen := (if has_secret then hex secret else "nosecret");
    Some "worker-two"
  in
  let dial_r2, accept_r2, _ =
    run_pair ~authenticate:auth_secret ~home:home_id.public_key
      ~secret:(Some (repeat '\007' 32)) ~machine:"worker-two"
  in
  fact "secret.seen" !seen;
  fact "secret.dial"
    (match dial_r2 with Ok (w, _) -> w | Error Refused -> "refused" | Error _ -> "exn");
  fact "secret.accept"
    (match accept_r2 with
     | Some (Ok (m, _, _)) -> m
     | Some (Error Refused) -> "refused"
     | _ -> "exn");
  (* authenticate deny -> both refuse *)
  let auth_deny ~key:_ ~has_secret:_ ~secret:_ = None in
  let dial_r3, accept_r3, _ =
    run_pair ~authenticate:auth_deny ~home:home_id.public_key ~secret:None
      ~machine:"x"
  in
  fact "deny.dial"
    (match dial_r3 with Ok _ -> "ok" | Error Refused -> "refused" | Error _ -> "exn");
  fact "deny.accept"
    (match accept_r3 with
     | Some (Ok _) -> "ok"
     | Some (Error Refused) -> "refused"
     | _ -> "exn");
  (* wrong home key -> dial refuses before proving itself *)
  let dial_r4, accept_r4, _ =
    run_pair ~authenticate:auth_ok ~home:worker_id.public_key ~secret:None
      ~machine:"x"
  in
  fact "wronghome.dial"
    (match dial_r4 with Ok _ -> "ok" | Error Refused -> "refused" | Error _ -> "exn");
  fact "wronghome.accept"
    (match accept_r4 with
     | Some (Ok _) -> "ok"
     | Some (Error Refused) -> "refused"
     | _ -> "exn");
  (* welcome slug: machine name needing slugification *)
  let auth_slug ~key:_ ~has_secret:_ ~secret:_ = Some "My Machine!" in
  let dial_r5, _, _ =
    run_pair ~authenticate:auth_slug ~home:home_id.public_key ~secret:None
      ~machine:"x"
  in
  fact "slug.welcome"
    (match dial_r5 with Ok (w, _) -> w | Error Refused -> "refused" | Error _ -> "exn");
  (* valid_machine_name / welcome_name matrix *)
  let names =
    [ "ab"; "a"; "local"; "a-b"; "-ab"; "Ab"; "a_b"; ""; repeat 'a' 63;
      repeat 'a' 64; "9lives"; "a9" ]
  in
  List.iteri
    (fun i n ->
      factb (Printf.sprintf "vmn%d" i) (valid_machine_name n);
      fact (Printf.sprintf "welcome%d" i) (welcome_name n))
    names;
  let welcomes = [ "My Machine!"; "9lives"; "!!!"; "a"; "UPPER_case"; repeat 'x' 100 ] in
  List.iteri
    (fun i n -> fact (Printf.sprintf "slug%d" i) (welcome_name n))
    welcomes

let case_hello () =
  case "hello";
  let show name bytes =
    match parse_hello bytes with
    | Ok h ->
        fact (name ^ ".ok") "ok";
        facti (name ^ ".protocol") h.protocol;
        fact (name ^ ".os") h.os;
        fact (name ^ ".arch") h.arch;
        fact (name ^ ".home") h.home;
        fact (name ^ ".shell") (opt_str h.shell);
        fact (name ^ ".instance") h.instance;
        fact (name ^ ".version") (opt_str h.version);
        fact (name ^ ".caps") (String.concat "," h.capabilities);
        fact (name ^ ".raw") (Json.to_string h.raw)
    | Error (Protocol_mismatch { worker; server }) ->
        fact (name ^ ".ok") (Printf.sprintf "mismatch:%d:%d" worker server)
    | Error Protocol_error -> fact (name ^ ".ok") "protocol_error"
  in
  let full =
    {|{"type":"hello","protocol":4,"os":"linux","arch":"x64","home":"/home/u","shell":"/bin/sh","instance":"inst1","version":"1.2.3","capabilities":["a","b",5],"processes":[]}|}
  in
  show "full" full;
  show "v3"
    {|{"type":"hello","protocol":3,"os":"win","arch":"arm","home":"C:\\Users\\u","instance":"i","processes":[1]}|};
  show "unc"
    {|{"type":"hello","protocol":4,"os":"win","arch":"arm","home":"\\\\server\\share","instance":"i","processes":[]}|};
  show "v2" {|{"type":"hello","protocol":2,"os":"l","arch":"x","home":"/h","instance":"i","processes":[]}|};
  show "v5" {|{"type":"hello","protocol":5,"os":"l","arch":"x","home":"/h","instance":"i","processes":[]}|};
  show "badjson" "not json";
  show "wrongtype" {|{"type":"bye","protocol":4}|};
  show "noproto" {|{"type":"hello"}|};
  show "protobig" {|{"type":"hello","protocol":9007199254740993,"os":"l","arch":"x","home":"/h","instance":"i","processes":[]}|};
  show "protofloat" {|{"type":"hello","protocol":3.5,"os":"l","arch":"x","home":"/h","instance":"i","processes":[]}|};
  show "protoexp" {|{"type":"hello","protocol":4e0,"os":"l","arch":"x","home":"/h","instance":"i","processes":[]}|};
  show "noos" {|{"type":"hello","protocol":4,"arch":"x","home":"/h","instance":"i","processes":[]}|};
  show "badhome" {|{"type":"hello","protocol":4,"os":"l","arch":"x","home":"relative","instance":"i","processes":[]}|};
  show "emptyhome" {|{"type":"hello","protocol":4,"os":"l","arch":"x","home":"","instance":"i","processes":[]}|};
  show "noprocesses" {|{"type":"hello","protocol":4,"os":"l","arch":"x","home":"/h","instance":"i"}|};
  show "processesobj" {|{"type":"hello","protocol":4,"os":"l","arch":"x","home":"/h","instance":"i","processes":{}}|};
  show "shellnum" {|{"type":"hello","protocol":4,"os":"l","arch":"x","home":"/h","shell":5,"instance":"i","processes":[]}|};
  show "capsobj" {|{"type":"hello","protocol":4,"os":"l","arch":"x","home":"/h","instance":"i","capabilities":{},"processes":[]}|};
  show "array" {|[]|};
  fact "hello_json.full"
    (Json.to_string
       (hello_json ~protocol:4 ~os:"linux" ~arch:"x64" ~home:"/home/u"
          ~shell:"/bin/sh" ~instance:"inst1" ~version:"1.2.3"
          ~capabilities:[ "a"; "b" ] ()));
  fact "hello_json.min"
    (Json.to_string
       (hello_json ~protocol:3 ~os:"win" ~arch:"arm" ~home:"C:\\" ~instance:"i" ()));
  fact "refusal.mismatch"
    (Json.to_string (refusal_json (Protocol_mismatch { worker = 2; server = 4 })));
  fact "refusal.error" (Json.to_string (refusal_json Protocol_error));
  fact "describe.error" (describe_refusal Protocol_error);
  fact "describe.old" (describe_refusal (Protocol_mismatch { worker = 2; server = 4 }));
  fact "describe.new" (describe_refusal (Protocol_mismatch { worker = 9; server = 4 }));
  fact "describe.eq" (describe_refusal (Protocol_mismatch { worker = 4; server = 4 }))


(* ---- Group C: Mux codec + sessions ---- *)

let frame_error_name = function
  | Mux.Bad_frame -> "bad_frame"
  | Mux.Too_long -> "too_long"
  | Mux.Flow_control -> "flow_control"

let pack_show = function
  | Ok s -> "ok:" ^ hex s
  | Error e -> "err:" ^ frame_error_name e

let frame_show = function
  | Mux.Settings s ->
      Printf.sprintf "settings:%d:%s:%s" s.Mux.control_credit
        (match s.Mux.max_bulk_payload with None -> "none" | Some v -> string_of_int v)
        (String.concat "," s.Mux.channels)
  | Mux.Open (ch, Mux.Bulk_read { path; range; initial_credit }) ->
      Printf.sprintf "open_read:%d:%s:%s:%d" ch path
        (match range with None -> "none" | Some (o, l) -> Printf.sprintf "%d+%d" o l)
        initial_credit
  | Mux.Open (ch, Mux.Bulk_write { path; mode; initial_credit }) ->
      Printf.sprintf "open_write:%d:%s:%s:%d" ch path mode initial_credit
  | Mux.Open_ack (ch, Mux.Ack_ok { initial_credit; info }) ->
      Printf.sprintf "ack_ok:%d:%d:%s" ch initial_credit
        (match info with None -> "none" | Some j -> Json.to_string j)
  | Mux.Open_ack (ch, Mux.Ack_error { code; message; fs_error }) ->
      Printf.sprintf "ack_err:%d:%d:%s:%s" ch code message
        (match fs_error with None -> "none" | Some j -> Json.to_string j)
  | Mux.Data { channel; fin; msg_end; payload } ->
      Printf.sprintf "data:%d:%b:%b:%s" channel fin msg_end (hex payload)
  | Mux.Window_update (ch, inc) -> Printf.sprintf "window:%d:%d" ch inc
  | Mux.Reset (ch, code, reason) ->
      Printf.sprintf "reset:%d:%d:%s" ch code
        (match reason with None -> "none" | Some r -> hex r)
  | Mux.Go_away (last, code, reason) ->
      Printf.sprintf "goaway:%d:%d:%s" last code
        (match reason with None -> "none" | Some r -> hex r)

let decode_show = function
  | Ok f -> "ok:" ^ frame_show f
  | Error e -> "err:" ^ frame_error_name e

let case_mux_codec () =
  case "mux_codec";
  let settings =
    { Mux.control_credit = 524288; max_bulk_payload = Some 65514;
      channels = [ "bulk-read"; "bulk-write" ] }
  in
  fact "enc.settings" (pack_show (Mux.encode_frame (Mux.Settings settings)));
  let settings2 =
    { Mux.control_credit = 262144; max_bulk_payload = None; channels = [] }
  in
  fact "enc.settings2" (pack_show (Mux.encode_frame (Mux.Settings settings2)));
  fact "enc.open_read"
    (pack_show
       (Mux.encode_frame
          (Mux.Open (3, Mux.Bulk_read { path = "/a/b"; range = Some (10, 20); initial_credit = 1000 }))));
  fact "enc.open_read_norange"
    (pack_show
       (Mux.encode_frame
          (Mux.Open (5, Mux.Bulk_read { path = "/x"; range = None; initial_credit = 0 }))));
  fact "enc.open_write"
    (pack_show
       (Mux.encode_frame
          (Mux.Open (4, Mux.Bulk_write { path = "/w"; mode = "append"; initial_credit = 42 }))));
  fact "enc.ack_ok"
    (pack_show
       (Mux.encode_frame
          (Mux.Open_ack (3, Mux.Ack_ok { initial_credit = 777; info = Some (Json.Object [ ("size", Json.Number "12") ]) }))));
  fact "enc.ack_ok_noinfo"
    (pack_show
       (Mux.encode_frame (Mux.Open_ack (3, Mux.Ack_ok { initial_credit = 1; info = None }))));
  fact "enc.ack_err"
    (pack_show
       (Mux.encode_frame
          (Mux.Open_ack
             (4, Mux.Ack_error { code = 5; message = "denied"; fs_error = Some (Json.Object [ ("kind", Json.String "EACCES") ]) }))));
  fact "enc.data"
    (pack_show
       (Mux.encode_frame (Mux.Data { channel = 3; fin = true; msg_end = true; payload = "abc" })));
  fact "enc.data_control"
    (pack_show
       (Mux.encode_frame (Mux.Data { channel = 1; fin = false; msg_end = false; payload = "{}" })));
  fact "enc.window" (pack_show (Mux.encode_frame (Mux.Window_update (3, 1000))));
  fact "enc.reset"
    (pack_show (Mux.encode_frame (Mux.Reset (3, 0, Some "bye"))));
  fact "enc.reset_none" (pack_show (Mux.encode_frame (Mux.Reset (3, 6, None))));
  fact "enc.reset_empty" (pack_show (Mux.encode_frame (Mux.Reset (3, 6, Some ""))));
  fact "enc.goaway"
    (pack_show (Mux.encode_frame (Mux.Go_away (7, 6, Some "draining"))));
  fact "enc.goaway_none" (pack_show (Mux.encode_frame (Mux.Go_away (0, 0, None))));
  (* encode errors *)
  fact "encerr.open_ch1"
    (pack_show (Mux.encode_frame (Mux.Open (1, Mux.Bulk_read { path = "/x"; range = None; initial_credit = 0 }))));
  fact "encerr.ack_ch0"
    (pack_show (Mux.encode_frame (Mux.Open_ack (0, Mux.Ack_ok { initial_credit = 0; info = None }))));
  fact "encerr.data_ch0"
    (pack_show (Mux.encode_frame (Mux.Data { channel = 0; fin = false; msg_end = false; payload = "x" })));
  fact "encerr.data_ctrl_fin"
    (pack_show (Mux.encode_frame (Mux.Data { channel = 1; fin = true; msg_end = false; payload = "x" })));
  fact "encerr.win_zero" (pack_show (Mux.encode_frame (Mux.Window_update (3, 0))));
  fact "encerr.win_ch0" (pack_show (Mux.encode_frame (Mux.Window_update (0, 5))));
  fact "encerr.win_big" (pack_show (Mux.encode_frame (Mux.Window_update (3, 4294967296))));
  fact "encerr.reset_code7" (pack_show (Mux.encode_frame (Mux.Reset (3, 7, None))));
  fact "encerr.reset_ch1" (pack_show (Mux.encode_frame (Mux.Reset (1, 0, None))));
  fact "encerr.reset_long"
    (pack_show (Mux.encode_frame (Mux.Reset (3, 0, Some (repeat 'r' 513)))));
  fact "encerr.goaway_code7" (pack_show (Mux.encode_frame (Mux.Go_away (0, 7, None))));
  fact "encerr.goaway_big" (pack_show (Mux.encode_frame (Mux.Go_away (4294967296, 0, None))));
  fact "encerr.data_toolong"
    (pack_show
       (Mux.encode_frame
          (Mux.Data { channel = 3; fin = false; msg_end = false; payload = repeat 'p' 65515 })));
  (* decode roundtrips *)
  let rt name frame =
    match Mux.encode_frame frame with
    | Ok bytes -> fact name (decode_show (Mux.decode_frame bytes))
    | Error e -> fact name ("encerr:" ^ frame_error_name e)
  in
  rt "rt.settings" (Mux.Settings settings);
  rt "rt.open_read" (Mux.Open (3, Mux.Bulk_read { path = "/a/b"; range = Some (10, 20); initial_credit = 1000 }));
  rt "rt.open_write" (Mux.Open (4, Mux.Bulk_write { path = "/w"; mode = "write"; initial_credit = 42 }));
  rt "rt.ack_ok" (Mux.Open_ack (3, Mux.Ack_ok { initial_credit = 777; info = Some (Json.Object [ ("size", Json.Number "12") ]) }));
  rt "rt.ack_err" (Mux.Open_ack (4, Mux.Ack_error { code = 5; message = "denied"; fs_error = None }));
  rt "rt.data" (Mux.Data { channel = 9; fin = false; msg_end = true; payload = "\000\001\002" });
  rt "rt.window" (Mux.Window_update (9, 4294967295));
  rt "rt.reset" (Mux.Reset (9, 4, Some "io fail"));
  rt "rt.goaway" (Mux.Go_away (4294967295, 6, Some "bye"));
  (* decode invalid *)
  let dec name bytes = fact name (decode_show (Mux.decode_frame bytes)) in
  dec "dec.short" "\016\000\000";
  dec "dec.kind0" "\000\000\000\000\000";
  dec "dec.kind8" "\128\000\000\000\000";
  dec "dec.settings_flags" "\017\000\000\000\000{}";
  dec "dec.settings_ch" "\016\000\000\000\001{}";
  dec "dec.settings_badjson" "\016\000\000\000\000xx";
  dec "dec.data_flags4" "\068\000\000\000\003x";
  dec "dec.data_ctrl_fin" "\065\000\000\000\001x";
  dec "dec.data_ch0" "\064\000\000\000\000x";
  dec "dec.win_3bytes" "\080\000\000\000\003\000\000\001";
  dec "dec.win_zero" "\080\000\000\000\003\000\000\000\000";
  dec "dec.reset_empty" "\096\000\000\000\003";
  dec "dec.reset_code7" "\096\000\000\000\003\007";
  dec "dec.reset_long" ("\096\000\000\000\003\000" ^ repeat 'r' 513);
  dec "dec.goaway_short" "\112\000\000\000\000\000\000\000\001";
  dec "dec.goaway_ch" "\112\000\000\000\001\000\000\000\001\000";
  dec "dec.open_ch1" "\032\000\000\000\001{}";
  (* crafted JSON payloads via pack *)
  let decp name kind channel payload =
    match Mux.pack kind 0 channel payload with
    | Ok bytes -> fact name (decode_show (Mux.decode_frame bytes))
    | Error e -> fact name ("packerr:" ^ frame_error_name e)
  in
  decp "set.v2" 1 0 {|{"version":2,"controlCredit":524288,"channels":[]}|};
  decp "set.credit_low" 1 0 {|{"version":1,"controlCredit":262143,"channels":[]}|};
  decp "set.credit_min" 1 0 {|{"version":1,"controlCredit":262144,"channels":[]}|};
  decp "set.credit_max" 1 0 {|{"version":1,"controlCredit":4294967295,"channels":[]}|};
  decp "set.credit_over" 1 0 {|{"version":1,"controlCredit":4294967296,"channels":[]}|};
  decp "set.chan_nonstring" 1 0 {|{"version":1,"controlCredit":262144,"channels":["a",5]}|};
  decp "set.maxbulk_low" 1 0 {|{"version":1,"controlCredit":262144,"maxBulkPayload":1023,"channels":[]}|};
  decp "set.maxbulk_min" 1 0 {|{"version":1,"controlCredit":262144,"maxBulkPayload":1024,"channels":[]}|};
  decp "set.maxbulk_max" 1 0 {|{"version":1,"controlCredit":262144,"maxBulkPayload":65514,"channels":[]}|};
  decp "set.maxbulk_over" 1 0 {|{"version":1,"controlCredit":262144,"maxBulkPayload":65515,"channels":[]}|};
  decp "set.maxbulk_str" 1 0 {|{"version":1,"controlCredit":262144,"maxBulkPayload":"x","channels":[]}|};
  decp "open.range_neg" 2 3 {|{"kind":"bulk-read","path":"/x","range":{"offset":-1,"length":5},"initialCredit":10}|};
  decp "open.range_ok" 2 3 {|{"kind":"bulk-read","path":"/x","range":{"offset":0,"length":0},"initialCredit":10}|};
  decp "open.mode_bad" 2 3 {|{"kind":"bulk-write","path":"/x","mode":"truncate","initialCredit":10}|};
  decp "open.credit_over" 2 3 {|{"kind":"bulk-read","path":"/x","initialCredit":4294967296}|};
  decp "open.nopath" 2 3 {|{"kind":"bulk-read","initialCredit":10}|};
  decp "open.kind_bad" 2 3 {|{"kind":"pty","path":"/x","initialCredit":10}|};
  decp "ack.credit_over" 3 3 {|{"ok":true,"initialCredit":4294967296}|};
  decp "ack.code7" 3 3 {|{"ok":false,"code":7,"message":"x"}|};
  decp "ack.nomsg" 3 3 {|{"ok":false,"code":1}|};
  decp "ack.okstr" 3 3 {|{"ok":"yes","initialCredit":5}|};
  (* truncate_reason *)
  let tr name r =
    fact name
      (match Mux.truncate_reason r with None -> "none" | Some s -> hex s)
  in
  tr "tr.none" None;
  tr "tr.empty" (Some "");
  tr "tr.short" (Some "hello");
  tr "tr.exact512" (Some (repeat 'a' 512));
  tr "tr.513" (Some (repeat 'a' 513));
  tr "tr.utf8_2byte" (Some (repeat 'a' 511 ^ "\195\169" ^ "zz"));
  tr "tr.utf8_3byte" (Some (repeat 'a' 510 ^ "\226\130\172" ^ "zz"));
  tr "tr.utf8_exact" (Some (repeat 'a' 510 ^ "\195\169"));
  tr "tr.cont_only" (Some (repeat '\128' 600));
  (* bulk write outcome *)
  fact "outcome.ok" (Mux.encode_bulk_write_outcome (Ok ()));
  fact "outcome.err"
    (Mux.encode_bulk_write_outcome
       (Error (Json.Object [ ("kind", Json.String "EIO"); ("message", Json.String "boom") ])));
  let od name text =
    fact name
      (match Mux.decode_bulk_write_outcome text with
       | None -> "none"
       | Some (Ok ()) -> "ok"
       | Some (Error j) -> "err:" ^ Json.to_string j)
  in
  od "outcome.dec_ok" {|{"ok":true}|};
  od "outcome.dec_err" {|{"ok":false,"error":{"kind":"EIO"}}|};
  od "outcome.dec_noerr" {|{"ok":false}|};
  od "outcome.dec_bad" "nope";
  od "outcome.dec_okstr" {|{"ok":"true"}|};
  (* is_mux_frame / continues *)
  factb "ismux.settings" (Mux.is_mux_frame "\016\000\000\000\000{}");
  factb "ismux.short" (Mux.is_mux_frame "\016\000");
  factb "ismux.kind0" (Mux.is_mux_frame "\000\000\000\000\000");
  factb "ismux.kind8" (Mux.is_mux_frame "\128\000\000\000\000");
  factb "cont.short" (Mux.continues "\064\000");
  factb "cont.ctrl_open" (Mux.continues "\064\000\000\000\001x");
  factb "cont.ctrl_end" (Mux.continues "\066\000\000\000\001x");
  factb "cont.data_ch3" (Mux.continues "\064\000\000\000\003x");
  factb "cont.settings" (Mux.continues "\016\000\000\000\000{}");
  fact "pack.ch_big" (pack_show (Mux.pack 4 0 4294967296 "x"));
  fact "pack.payload_big" (pack_show (Mux.pack 4 0 3 (repeat 'p' 65515)))

let wait_until pred =
  let deadline = Unix.gettimeofday () +. 15.0 in
  let rec go () =
    if pred () then true
    else if Unix.gettimeofday () > deadline then false
    else begin
      Thread.delay 0.005;
      go ()
    end
  in
  go ()

(* Bytecode AES-GCM moves the 600KB control message at ~12s per
   65KB piece, so its waits need minutes, not seconds. *)
let wait_until_long pred =
  let deadline = Unix.gettimeofday () +. 600.0 in
  let rec go () =
    if pred () then true
    else if Unix.gettimeofday () > deadline then false
    else begin
      Thread.delay 0.05;
      go ()
    end
  in
  go ()

let chan_error_show exn =
  match exn with
  | Mux.Channel_error { code; message; fs_error } ->
      Printf.sprintf "chan:%d:%s:%s" code message
        (match fs_error with None -> "none" | Some j -> Json.to_string j)
  | Refused -> "refused"
  | Closed -> "closed"
  | exn -> "exn:" ^ Printexc.to_string exn

let attempt_chan f =
  try "ok:" ^ f () with exn -> chan_error_show exn

let mux_pair ~home_budgets ~worker_budgets ~on_open_worker =
  let ca, cb, ab, ba = carrier_pair () in
  let ti, tr = transport_pair () in
  let cia = make_ciphers ti and cib = make_ciphers tr in
  let home_control = ref [] in
  let worker_control = ref [] in
  let home =
    Mux.open_session ca cia ~role:Mux.Home ~budgets:home_budgets
      ~on_control:(fun s -> home_control := s :: !home_control) ()
  in
  let worker =
    Mux.open_session cb cib ~role:Mux.Worker ~budgets:worker_budgets
      ~on_control:(fun s -> worker_control := s :: !worker_control)
      ~on_open:on_open_worker ()
  in
  (home, worker, home_control, worker_control, ab, ba)

let case_mux_session () =
  case "mux_session";
  let on_open_worker incoming =
    match incoming.Mux.incoming_open with
    | Mux.Bulk_read { path; _ } ->
        if path = "/hold" then
          ignore (incoming.Mux.accept ~initial_credit:1000 ~info:None)
        else if path = "/denied" then
          incoming.Mux.reject ~code:5 ~message:"denied"
            ~fs_error:(Some (Json.Object [ ("kind", Json.String "EACCES"); ("message", Json.String "no") ]))
        else
          (match
             incoming.Mux.accept ~initial_credit:100000
               ~info:(Some (Json.Object [ ("size", Json.Number "5") ]))
           with
           | Some ch ->
               Mux.channel_send ch "hello";
               Mux.channel_send ch " world";
               Mux.channel_finish ch
           | None -> ())
    | Mux.Bulk_write _ ->
        (match incoming.Mux.accept ~initial_credit:50000 ~info:None with
         | Some ch ->
             let data = Mux.channel_collect ch in
             Mux.channel_send ch ~msg_end:true
               (Mux.encode_bulk_write_outcome
                  (if data = "payload-data" then Ok ()
                   else Error (Json.Object [ ("kind", Json.String "EBAD") ])));
             Mux.channel_finish ch
         | None -> ())
  in
  let home, worker, home_control, worker_control, _ab, _ba =
    mux_pair ~home_budgets:Mux.default_budgets ~worker_budgets:Mux.default_budgets
      ~on_open_worker
  in
  factb "settings.home"
    (wait_until (fun () -> home.Mux.peer_settings_received));
  factb "settings.worker"
    (wait_until (fun () -> worker.Mux.peer_settings_received));
  facti "credit.home_send" home.Mux.control_send_credit;
  facti "credit.worker_send" worker.Mux.control_send_credit;
  facti "credit.home_recv" home.Mux.control_recv_credit;
  facti "credit.worker_recv" worker.Mux.control_recv_credit;
  facti "maxbulk.home" home.Mux.peer_max_bulk_payload;
  (* control small *)
  Mux.send_control home {|{"type":"ping"}|};
  factb "control.got" (wait_until (fun () -> !worker_control <> []));
  fact "control.msg" (match !worker_control with m :: _ -> m | [] -> "none");
  Mux.send_control worker {|{"type":"pong"}|};
  factb "control.got2" (wait_until (fun () -> !home_control <> []));
  fact "control.msg2" (match !home_control with m :: _ -> m | [] -> "none");
  (* control 600KB with window updates *)
  let big = String.init 600000 (fun i -> Char.chr (i mod 251)) in
  Mux.send_control home big;
  factb "control.big.got"
    (wait_until_long (fun () -> List.length !worker_control >= 2));
  (match !worker_control with
   | m :: _ ->
       facti "control.big.len" (String.length m);
       fact "control.big.sha" (hex (sha256 m))
   | [] -> fact "control.big.len" "none");
  ignore
    (wait_until_long (fun () ->
         home.Mux.control_send_credit = worker.Mux.control_recv_credit
         && home.Mux.control_send_credit > 524288));
  Thread.delay 0.3;
  factb "control.big.credit_restored"
    (home.Mux.control_send_credit = 524288);
  (* exact credits depend on writer/window-update interleaving
     (the consumed double-count makes chunk boundaries visible),
     so pin the quiescence invariants instead *)
  factb "credit.equal_after"
    (home.Mux.control_send_credit = worker.Mux.control_recv_credit);
  factb "credit.grown_after" (home.Mux.control_send_credit > 524288);
  (* bulk read *)
  let ch =
    Mux.open_channel home
      (Mux.Bulk_read { path = "/file"; range = None; initial_credit = 200000 })
  in
  facti "read.channel_id" ch.Mux.channel_id;
  fact "read.ack"
    (match ch.Mux.ack with
     | Mux.Ack_ok { initial_credit; info } ->
         Printf.sprintf "ok:%d:%s" initial_credit
           (match info with None -> "none" | Some j -> Json.to_string j)
     | Mux.Ack_error { code; message; _ } -> Printf.sprintf "err:%d:%s" code message);
  fact "read.data" (attempt_chan (fun () -> Mux.channel_collect ch));
  facti "read.home_channels" (Mux.open_channels home);
  facti "read.worker_channels" (Mux.open_channels worker);
  (* bulk write *)
  let chw =
    Mux.open_channel home
      (Mux.Bulk_write { path = "/w"; mode = "write"; initial_credit = 100000 })
  in
  facti "write.channel_id" chw.Mux.channel_id;
  Mux.channel_send chw "payload-";
  Mux.channel_send chw "data";
  Mux.channel_finish chw;
  fact "write.outcome" (attempt_chan (fun () -> Mux.channel_collect chw));
  (* rejected open *)
  fact "reject"
    (attempt_chan (fun () ->
         ignore
           (Mux.open_channel home
              (Mux.Bulk_read { path = "/denied"; range = None; initial_credit = 1000 }));
         "opened"));
  (* reset from home *)
  let chr =
    Mux.open_channel home
      (Mux.Bulk_read { path = "/hold"; range = None; initial_credit = 1000 })
  in
  Mux.channel_reset chr 0 (Some "enough");
  fact "reset.recv"
    (attempt_chan (fun () ->
         match Mux.channel_receive chr with Some s -> s | None -> "<fin>"));
  factb "reset.tombstone" (wait_until (fun () -> Mux.open_channels worker = 0));
  (* go_away *)
  Mux.go_away home 6 (Some "draining");
  factb "goaway.seen" (wait_until (fun () -> worker.Mux.peer_go_away <> None));
  fact "goaway.open"
    (attempt_chan (fun () ->
         ignore
           (Mux.open_channel worker
              (Mux.Bulk_read { path = "/x"; range = None; initial_credit = 10 }));
         "opened"));
  fact "goaway.open_home"
    (attempt_chan (fun () ->
         ignore
           (Mux.open_channel home
              (Mux.Bulk_read { path = "/x"; range = None; initial_credit = 10 }));
         "opened"));
  (* send_control oversize *)
  fact "control.oversize"
    (attempt (fun () -> Mux.send_control home (String.make (16 * 1024 * 1024 + 1) 'a'); ""))

let case_mux_budget () =
  case "mux_budget";
  let budgets = { Mux.control = 524288; pty = 1000; mcp = 1000; bulk = 100000 } in
  let accepted = ref [] in
  let on_open_worker incoming =
    let credit =
      match incoming.Mux.incoming_open with
      | Mux.Bulk_read { path = "/c"; _ } -> 100
      | _ -> 80000
    in
    match incoming.Mux.accept ~initial_credit:credit ~info:None with
    | Some ch -> accepted := ch :: !accepted
    | None -> ()
  in
  let home, worker, _hc, _wc, _ab, _ba =
    mux_pair ~home_budgets:budgets ~worker_budgets:budgets ~on_open_worker
  in
  ignore (wait_until (fun () -> home.Mux.peer_settings_received));
  facti "budget.initial" (Mux.available_budget home Mux.Bulk);
  let ch1 =
    Mux.open_channel home
      (Mux.Bulk_read { path = "/a"; range = None; initial_credit = 80000 })
  in
  fact "ch1.ack_credit"
    (match ch1.Mux.ack with
     | Mux.Ack_ok { initial_credit; _ } -> string_of_int initial_credit
     | _ -> "err");
  facti "budget.after1" (Mux.available_budget home Mux.Bulk);
  (* second open blocks on budget until first channel finishes *)
  let ch2_result = ref None in
  let th =
    Thread.create
      (fun () ->
        ch2_result :=
          Some
            (try
               Ok
                 (Mux.open_channel home
                    (Mux.Bulk_read { path = "/b"; range = None; initial_credit = 80000 }))
             with exn -> Error exn))
      ()
  in
  Thread.delay 0.2;
  factb "ch2.blocked" (!ch2_result = None);
  (* worker finishes ch1's peer -> home receives fin -> budget returns *)
  (match !accepted with
   | wch :: _ -> Mux.channel_finish wch
   | [] -> ());
  fact "ch1.collect" (attempt_chan (fun () -> Mux.channel_collect ch1));
  Thread.join th;
  fact "ch2.opened"
    (match !ch2_result with
     | Some (Ok ch2) ->
         (match ch2.Mux.ack with
          | Mux.Ack_ok { initial_credit; _ } -> string_of_int initial_credit
          | _ -> "err")
     | Some (Error exn) -> chan_error_show exn
     | None -> "none");
  facti "budget.after2" (Mux.available_budget home Mux.Bulk);
  facti "budget.worker_after" (Mux.available_budget worker Mux.Bulk);
  (* min window: reserve below min_channel_window still reserves min? *)
  let ch3 =
    Mux.open_channel home
      (Mux.Bulk_read { path = "/c"; range = None; initial_credit = 100 })
  in
  fact "ch3.ack_credit"
    (match ch3.Mux.ack with
     | Mux.Ack_ok { initial_credit; _ } -> string_of_int initial_credit
     | _ -> "err");
  facti "budget.after3" (Mux.available_budget home Mux.Bulk)

let case_mux_snapshot () =
  case "mux_snapshot";
  let on_open_worker incoming =
    match incoming.Mux.accept ~initial_credit:1000 ~info:None with
    | Some ch -> (
        match incoming.Mux.incoming_open with
        | Mux.Bulk_read { path = "/hold"; _ } -> ()
        | _ -> Mux.channel_finish ch)
    | None -> ()
  in
  let home, worker, _hc, worker_control, _ab, _ba =
    mux_pair ~home_budgets:Mux.default_budgets ~worker_budgets:Mux.workerd_budgets
      ~on_open_worker
  in
  ignore (wait_until (fun () -> home.Mux.peer_settings_received && worker.Mux.peer_settings_received));
  Mux.send_control home "hello-control";
  ignore (wait_until (fun () -> !worker_control <> []));
  let ch =
    Mux.open_channel home
      (Mux.Bulk_read { path = "/f"; range = None; initial_credit = 1000 })
  in
  ignore (attempt_chan (fun () -> Mux.channel_collect ch));
  factb "snap.quiet"
    (wait_until (fun () -> Mux.open_channels home = 0 && Mux.open_channels worker = 0));
  Thread.delay 0.1;
  let show_snap name s =
    match Mux.snapshot s with
    | None -> fact name "none"
    | Some st ->
        fact name
          (Printf.sprintf "cs=%d cr=%d cc=%d cw=%d nc=%d lr=%d mb=%d ps=%b" st.Mux.cs
             st.Mux.cr st.Mux.cc st.Mux.cw st.Mux.nc st.Mux.lr st.Mux.mb st.Mux.ps)
  in
  show_snap "snap.home" home;
  show_snap "snap.worker" worker;
  (* resume with initial_state *)
  (match (Mux.snapshot home, Mux.snapshot worker) with
   | Some hs, Some ws ->
       let ca, cb, _ab2, _ba2 = carrier_pair () in
       let ti, tr = transport_pair () in
       let cia = make_ciphers ti and cib = make_ciphers tr in
       let wc2 = ref [] in
       let home2 =
         Mux.open_session ca cia ~role:Mux.Home ~initial_state:hs
           ~on_control:(fun _ -> ()) ()
       in
       let worker2 =
         Mux.open_session cb cib ~role:Mux.Worker ~budgets:Mux.workerd_budgets
           ~initial_state:ws
           ~on_control:(fun s -> wc2 := s :: !wc2) ~on_open:on_open_worker ()
       in
       facti "resume.home_next" home2.Mux.next_channel_id;
       facti "resume.worker_next" worker2.Mux.next_channel_id;
       facti "resume.home_credit" home2.Mux.control_send_credit;
       Mux.send_control home2 "after-resume";
       factb "resume.control" (wait_until (fun () -> !wc2 <> []));
       let ch2 =
         Mux.open_channel home2
           (Mux.Bulk_read { path = "/f"; range = None; initial_credit = 1000 })
       in
       facti "resume.channel_id" ch2.Mux.channel_id;
       ignore (attempt_chan (fun () -> Mux.channel_collect ch2));
       show_snap "snap.home2" home2
   | _ -> fact "resume" "skip");
  (* snapshot blocked by open channel *)
  let chx =
    Mux.open_channel home
      (Mux.Bulk_read { path = "/hold"; range = None; initial_credit = 1000 })
  in
  ignore chx;
  show_snap "snap.busy" home;
  (* 16MiB control overflow via poked pending state *)
  let home3, worker3, _hc3, _wc3, ab3, _ba3 =
    mux_pair ~home_budgets:Mux.default_budgets ~worker_budgets:Mux.default_budgets
      ~on_open_worker:(fun _ -> ())
  in
  ignore (wait_until (fun () -> worker3.Mux.peer_settings_received));
  worker3.Mux.control_pending_in <- [ String.make (16 * 1024 * 1024) 'x' ];
  worker3.Mux.control_pending_bytes <- 16 * 1024 * 1024;
  worker3.Mux.control_recv_credit <- 100000;
  Mux.send_control home3 "z";
  factb "overflow.closed" (wait_until (fun () -> Mux.is_closed worker3));
  Thread.delay 0.3;
  factb "overflow.home_closed" (Mux.is_closed home3);
  (* tombstone cap *)
  let home4, _worker4, _hc4, _wc4, _ab4, _ba4 =
    mux_pair ~home_budgets:Mux.default_budgets ~worker_budgets:Mux.default_budgets
      ~on_open_worker:(fun incoming ->
        match incoming.Mux.accept ~initial_credit:1000 ~info:None with
        | Some ch -> Mux.channel_finish ch
        | None -> ())
  in
  for i = 2 to 514 do
    Mux.record_tombstone home4 i
  done;
  factb "tomb.2" (Mux.is_closed_channel home4 2);
  factb "tomb.3" (Mux.is_closed_channel home4 3);
  factb "tomb.514" (Mux.is_closed_channel home4 514);
  facti "tomb.count" (List.length home4.Mux.tombstone_order);
  (* busy listener: channel 3 is tombstoned above, and an ack for a
     tombstoned channel is ignored, so open past the tombstones *)
  home4.Mux.next_channel_id <- 515;
  let counts = ref [] in
  let _unsub = Mux.on_channels_change home4 (fun n -> counts := n :: !counts) in
  let _ch5 =
    Mux.open_channel home4
      (Mux.Bulk_read { path = "/f"; range = None; initial_credit = 1000 })
  in
  ignore (wait_until (fun () -> Mux.open_channels home4 = 0));
  Thread.delay 0.05;
  fact "busy.counts"
    (String.concat "," (List.map string_of_int (List.rev !counts)))

(* ---- Group D: registry + sqlite ---- *)

let inv_err_show = function
  | Invalid_name _ -> "invalid"
  | Already_paired _ -> "paired"
  | Join_too_long _ -> "too_long"

let case_registry () =
  case "registry";
  let identity =
    match identity_of_seed (repeat '\031' 32) with
    | Some i -> i
    | None -> failwith "identity"
  in
  let reg = make_registry identity in
  let reach =
    [ Json.Object
        [ ("type", Json.String "url"); ("url", Json.String "https://x.example") ] ]
  in
  let k1 = repeat '\001' 32 and k2 = repeat '\002' 32 in
  let k3 = repeat '\003' 32 and k5 = repeat '\005' 32 in
  (match invite reg ~name:"Bad!" ~reach ~replace:false with
   | Error e -> fact "invite.badname" (inv_err_show e)
   | Ok _ -> fact "invite.badname" "ok");
  let secret1 =
    match invite reg ~name:"m-one" ~reach ~replace:false with
    | Error e -> fact "invite.ok" (inv_err_show e); ""
    | Ok (join_text, expires) -> (
        let now = now_ms () in
        factb "invite.ttl" (expires - now >= 290000 && expires - now <= 300000);
        match Join.decode join_text with
        | None -> fact "invite.decode" "none"; ""
        | Some v ->
            factb "invite.home" (v.home = identity.public_key);
            facti "invite.secret_len" (String.length v.secret);
            fact "invite.reach" (Json.to_string (Json.Array v.reach));
            v.secret)
  in
  fact "join.wrong" (opt_str (join reg ~secret:(repeat '\009' 32) ~key:k1));
  fact "join.ok" (opt_str (join reg ~secret:secret1 ~key:k1));
  fact "join.again" (opt_str (join reg ~secret:secret1 ~key:k1));
  fact "identify.k1" (opt_str (identify reg k1));
  fact "identify.k2" (opt_str (identify reg k2));
  fact "identify.short" (opt_str (identify reg (repeat '\001' 31)));
  fact "auth.key" (opt_str (authenticate reg ~key:k1 ~has_secret:false ~secret:""));
  fact "auth.unknown"
    (opt_str (authenticate reg ~key:k2 ~has_secret:false ~secret:""));
  let secret2 =
    match invite reg ~name:"m-two" ~reach ~replace:false with
    | Ok (join_text, _) -> (
        match Join.decode join_text with Some v -> v.secret | None -> "")
    | Error _ -> ""
  in
  fact "auth.join"
    (opt_str (authenticate reg ~key:k2 ~has_secret:true ~secret:secret2));
  (match invite reg ~name:"m-one" ~reach ~replace:false with
   | Error e -> fact "invite.paired" (inv_err_show e)
   | Ok _ -> fact "invite.paired" "ok");
  let secret3 =
    match invite reg ~name:"m-one" ~reach ~replace:true with
    | Ok (join_text, _) -> (
        match Join.decode join_text with Some v -> v.secret | None -> "")
    | Error _ -> ""
  in
  fact "join.replace" (opt_str (join reg ~secret:secret3 ~key:k3));
  fact "identify.old" (opt_str (identify reg k1));
  fact "identify.new" (opt_str (identify reg k3));
  let secret4 =
    match invite reg ~name:"m-three" ~reach ~replace:false with
    | Ok (join_text, _) -> (
        match Join.decode join_text with Some v -> v.secret | None -> "")
    | Error _ -> ""
  in
  fact "join.duplicate" (opt_str (join reg ~secret:secret4 ~key:k3));
  fact "join.spent" (opt_str (join reg ~secret:secret4 ~key:k5));
  factb "mthree.paired" (is_paired reg "m-three");
  factb "mthree.known" (known reg "m-three");
  let secret5 =
    match invite reg ~name:"m-four" ~reach ~replace:false with
    | Ok (join_text, _) -> (
        match Join.decode join_text with Some v -> v.secret | None -> "")
    | Error _ -> ""
  in
  (match entry_of reg "m-four" with
   | Some e -> e.invitation <- Some (secret_digest secret5, now_ms () - 1000, false)
   | None -> ());
  fact "join.expired" (opt_str (join reg ~secret:secret5 ~key:k5));
  factb "mfour.inv_cleared"
    (match entry_of reg "m-four" with
     | Some e -> e.invitation = None
     | None -> false);
  let big_reach =
    [ Json.Object
        [ ("type", Json.String "url"); ("url", Json.String (repeat 'a' 4000)) ] ]
  in
  (match invite reg ~name:"m-five" ~reach:big_reach ~replace:false with
   | Error e -> fact "invite.toolong" (inv_err_show e)
   | Ok _ -> fact "invite.toolong" "ok");
  facti "toolong.len"
    (Join.encoded_length ~reach:big_reach ~expires:1234567890123);
  factb "mfive.known" (known reg "m-five");
  factb "remove.two" (remove reg "m-two");
  factb "remove.again" (remove reg "m-two");
  factb "mtwo.known" (known reg "m-two");
  fact "identify.k2_after" (opt_str (identify reg k2));
  (match entry_of reg "m-three" with
   | Some e -> e.refused <- Some (Protocol_mismatch { worker = 2; server = 4 })
   | None -> ());
  fact "list" (Json.to_string (list_json reg));
  factb "mone.online" (is_online reg "m-one");
  factb "mone.paired" (is_paired reg "m-one")

let case_attach_db () =
  case "attach_db";
  let identity =
    match identity_of_seed (repeat '\031' 32) with
    | Some i -> i
    | None -> failwith "identity"
  in
  let path = Filename.temp_file "ml-attach" ".db" in
  let store =
    match Sqlite_store.open_store path with
    | Ok s -> s
    | Error _ -> failwith "open_store"
  in
  let k1 = repeat '\001' 32 and k2 = repeat '\002' 32 in
  let k9 = repeat '\009' 32 in
  let s1 = repeat 'Q' 32 in
  let exec_ok script =
    match Sqlite_store.exec store script with Ok _ -> () | Error _ -> failwith "seed"
  in
  let machine_row name key =
    exec_ok
      ("INSERT INTO machine (id, key, time_created) VALUES ("
      ^ Sqlite_store.sql_text name ^ ", "
      ^ (match key with None -> "NULL" | Some k -> Sqlite_store.sql_text k)
      ^ ", 1);")
  in
  machine_row "b-machine" (Some (base64url_encode k2));
  machine_row "a-machine" None;
  machine_row "c-machine" (Some "!!!notb64");
  machine_row "d-machine" (Some (base64url_encode (repeat '\004' 16)));
  let kv_row name value =
    exec_ok
      ("INSERT INTO kv (key, value, time_created, time_updated) VALUES ("
      ^ Sqlite_store.sql_text ("machine.invite:" ^ name) ^ ", "
      ^ Sqlite_store.sql_text value ^ ", 1, 1);")
  in
  let inv_json hash expires replace =
    Json.to_string
      (Json.Object
         [
           ("hash", Json.String hash);
           ("expires", Json.Number (string_of_int expires));
           ("replace", Json.Bool replace);
         ])
  in
  let now = now_ms () in
  kv_row "a-machine" (inv_json (secret_digest s1) (now + 60000) false);
  kv_row "e-machine" (inv_json (secret_digest s1) (now - 1000) false);
  kv_row "ghost" (inv_json (secret_digest s1) (now + 60000) false);
  kv_row "b-machine" "{oops";
  kv_row "c-machine"
    (Json.to_string
       (Json.Object
          [
            ("hash", Json.Number "123");
            ("expires", Json.Number (string_of_int (now + 60000)));
            ("replace", Json.Bool false);
          ]));
  let reg = make_registry identity in
  Hashtbl.replace reg.machines "b-machine"
    {
      name = "b-machine";
      key = Some k1;
      invitation = None;
      connection = None;
      refused = None;
    };
  Hashtbl.replace reg.machines "e-machine"
    {
      name = "e-machine";
      key = None;
      invitation = None;
      connection = None;
      refused = None;
    };
  attach_db reg store;
  fact "list" (Json.to_string (list_json reg));
  fact "identify.k1" (opt_str (identify reg k1));
  fact "identify.k2" (opt_str (identify reg k2));
  fact "join.s1" (opt_str (join reg ~secret:s1 ~key:k9));
  let kv_keys =
    match Sqlite_store.query store [ "key" ] "FROM kv ORDER BY key" with
    | Ok rows ->
        String.concat ","
          (List.filter_map (function [ Some k ] -> Some k | _ -> None) rows)
    | Error _ -> "error"
  in
  fact "kv.keys" kv_keys;
  let a_key =
    match
      Sqlite_store.query store [ "key" ] "FROM machine WHERE id = 'a-machine'"
    with
    | Ok [ [ Some k ] ] -> k
    | _ -> "?"
  in
  factb "a.key_persisted" (a_key = base64url_encode k9);
  attach_db reg store;
  fact "list2" (Json.to_string (list_json reg));
  fact "join.s1_again" (opt_str (join reg ~secret:s1 ~key:k9));
  Sys.remove path

(* ---- Group E: connection / rpc / driver / fs ---- *)

let hello_with_processes base processes =
  match base with
  | Json.Object fields ->
      Json.Object
        (List.map
           (fun (k, v) -> if k = "processes" then (k, processes) else (k, v))
           fields)
  | _ -> base

type serve_pair = {
  sp_reg : registry;
  sp_conn : connection;
  sp_worker : worker;
  sp_ab : chan;
  sp_ba : chan;
  sp_home : identity;
  sp_wid : identity;
  sp_msgs : Json.t list ref;
}

let serve_on reg home_id worker_id ~protocol ~capabilities ~instance
    ~processes () =
  let ca, cb, ab, ba = carrier_pair () in
  let conn_ref = ref None in
  let _serve_thread =
    Thread.create
      (fun () ->
        try conn_ref := Some (serve reg ca) with _ -> ())
      ()
  in
  let hello =
    hello_with_processes
      (hello_json ~protocol ~os:"linux" ~arch:"x64" ~home:"/home" ~instance
         ~capabilities ())
      processes
  in
  let worker =
    if protocol = 4 then
      worker_connect_mux cb ~home:home_id.public_key ~identity:worker_id
        ~hello ()
    else
      worker_connect cb ~home:home_id.public_key ~identity:worker_id ~hello ()
  in
  ignore (wait_until (fun () -> !conn_ref <> None));
  let conn = match !conn_ref with Some c -> c | None -> failwith "serve" in
  let msgs = ref [] in
  let _fs_thread =
    Thread.create
      (fun () ->
        worker_serve_fs worker ~on_message:(fun json ->
            msgs := json :: !msgs;
            match string_field json "type" with
            | Some "update" ->
                let req = Json.find "req" json in
                worker_send worker
                  (Json.Object
                     ((("type", Json.String "update")
                       :: (match req with Some r -> [ ("req", r) ] | None -> []))
                     @ [ ("state", Json.String "current") ]))
            | _ -> ()))
      ()
  in
  {
    sp_reg = reg;
    sp_conn = conn;
    sp_worker = worker;
    sp_ab = ab;
    sp_ba = ba;
    sp_home = home_id;
    sp_wid = worker_id;
    sp_msgs = msgs;
  }

let serve_pair ~protocol ~capabilities ~instance ~processes () =
  let home_id =
    match identity_of_seed (repeat '\031' 32) with
    | Some i -> i
    | None -> failwith "home identity"
  in
  let worker_id =
    match identity_of_seed (repeat '\032' 32) with
    | Some i -> i
    | None -> failwith "worker identity"
  in
  let reg = make_registry home_id in
  Hashtbl.replace reg.machines "w-one"
    {
      name = "w-one";
      key = Some worker_id.public_key;
      invitation = None;
      connection = None;
      refused = None;
    };
  serve_on reg home_id worker_id ~protocol ~capabilities ~instance ~processes
    ()

let sp_disconnect sp =
  chan_close sp.sp_ab;
  chan_close sp.sp_ba

let fs_err_show = function
  | Ok _ -> "ok"
  | Error e -> e.kind ^ ":" ^ e.message

let fs_result_show = function
  | Ok j -> "ok:" ^ Json.to_string j
  | Error e -> e.kind ^ ":" ^ e.message

let case_conn_rpc () =
  case "conn_rpc";
  let dir = Filename.temp_file "ml-conn" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let fpath = Filename.concat dir "f.txt" in
  let oc = open_out_bin fpath in
  output_string oc "hello fs";
  close_out oc;
  let sp =
    serve_pair ~protocol:4 ~capabilities:[] ~instance:"inst-1"
      ~processes:(Json.Array []) ()
  in
  let conn = sp.sp_conn in
  factb "conn.alive" conn.alive;
  fact "fs.stat"
    (match fs_stat conn fpath with
     | Ok j ->
         Printf.sprintf "%s:%d"
           (Option.value (string_field j "type") ~default:"?")
           (Option.value (int_field j "size") ~default:(-1))
     | Error e -> e.kind ^ ":" ^ e.message);
  (match
     rpc conn (fun req ->
         Json.Object
           [
             ("type", Json.String "fs");
             ("req", Json.Number (string_of_int req));
             ("call", Json.String "bogus");
             ("path", Json.String fpath);
           ])
   with
   | Some reply ->
       fact "rpc.bogus"
         (match Json.find "error" reply with
          | Some e ->
              Option.value (string_field e "kind") ~default:"?"
              ^ ":"
              ^ Option.value (string_field e "message") ~default:"?"
          | None -> "noerror")
   | None -> fact "rpc.bogus" "none");
  worker_send sp.sp_worker
    (Json.Object [ ("type", Json.String "note"); ("x", Json.Number "1") ]);
  factb "inbox.got" (wait_until (fun () -> not (Queue.is_empty conn.inbox)));
  fact "inbox.first"
    (if Queue.is_empty conn.inbox then "none"
     else Json.to_string (Queue.peek conn.inbox));
  let handled = ref [] in
  conn.handler <- Some (fun json -> handled := json :: !handled);
  worker_send sp.sp_worker
    (Json.Object [ ("type", Json.String "note2") ]);
  factb "handler.got" (wait_until (fun () -> !handled <> []));
  fact "handler.first"
    (match !handled with j :: _ -> Json.to_string j | [] -> "none");
  facti "inbox.len_after_handler" (Queue.length conn.inbox);
  conn.handler <- None;
  worker_send sp.sp_worker
    (Json.Object
       [
         ("type", Json.String "fs");
         ("req", Json.Number "999");
         ("ok", Json.Bool true);
       ]);
  factb "inbox.wrongreq"
    (wait_until (fun () -> Queue.length conn.inbox >= 2));
  fact "inbox.second"
    (let items = Queue.fold (fun acc j -> j :: acc) [] conn.inbox in
     match List.rev items with
     | _ :: second :: _ -> Json.to_string second
     | _ -> "none");
  worker_send sp.sp_worker
    (hello_json ~protocol:4 ~os:"linux" ~arch:"x64" ~home:"home"
       ~instance:"inst-1" ());
  Thread.delay 0.2;
  factb "second_hello.alive" conn.alive;
  fact "second_hello.fs" (fs_err_show (fs_stat conn fpath));
  (match sp.sp_worker.worker_mux with
   | Some mux -> Mux.send_control mux "not json"
   | None -> ());
  Thread.delay 0.2;
  factb "badjson.alive" conn.alive;
  fact "badjson.fs" (fs_err_show (fs_stat conn fpath));
  sp_disconnect sp;
  factb "dead.alive" (wait_until (fun () -> not conn.alive));
  fact "dead.rpc"
    (match rpc conn (fun _ -> Json.Object [ ("type", Json.String "x") ]) with
     | None -> "none"
     | Some _ -> "some");
  fact "dead.fs" (fs_err_show (fs_stat conn fpath));
  (* non-mux *)
  let sp3 =
    serve_pair ~protocol:3 ~capabilities:[] ~instance:"inst-3"
      ~processes:(Json.Array []) ()
  in
  fact "nm.fs" (fs_err_show (fs_stat sp3.sp_conn fpath));
  worker_send sp3.sp_worker
    (hello_json ~protocol:3 ~os:"linux" ~arch:"x64" ~home:"home"
       ~instance:"inst-3" ());
  factb "nm.second_hello.dead" (wait_until (fun () -> not sp3.sp_conn.alive));
  fact "nm.dead.fs" (fs_err_show (fs_stat sp3.sp_conn fpath));
  sp_disconnect sp3;
  Sys.remove fpath;
  Unix.rmdir dir

let exit_show json =
  let code =
    match Json.find "code" json with
    | Some (Json.Number n) -> n
    | Some Json.Null -> "null"
    | _ -> "?"
  in
  let signal = Option.value (string_field json "signal") ~default:"-" in
  let bytes = Option.value (int_field json "bytes") ~default:(-1) in
  Printf.sprintf "code=%s signal=%s bytes=%d" code signal bytes

let case_driver_worker () =
  case "driver_worker";
  let dir = Filename.temp_file "ml-drv" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  (* capability-negative pair *)
  let sp0 =
    serve_pair ~protocol:4 ~capabilities:[] ~instance:"inst-0"
      ~processes:(Json.Array []) ()
  in
  let drv0 = driver_create sp0.sp_reg "w-one" in
  (match
     driver_start drv0 ~argv:[ "/bin/echo"; "x" ] ~cwd:"/"
       ~output_file:(Filename.concat dir "o.txt") ()
   with
   | Error m -> fact "start.nocap" m
   | Ok _ -> fact "start.nocap" "ok");
  sp_disconnect sp0;
  (* main pair *)
  let sp =
    serve_pair ~protocol:4 ~capabilities:[ "output-file" ] ~instance:"inst-1"
      ~processes:(Json.Array []) ()
  in
  let drv = driver_create sp.sp_reg "w-one" in
  let outputs = ref [] in
  let losts = ref [] in
  drv.on_output <-
    Some (fun id stream data -> outputs := (id, stream, data) :: !outputs);
  drv.on_lost <- Some (fun id message -> losts := (id, message) :: !losts);
  let out_concat id stream =
    List.rev !outputs
    |> List.filter (fun (i, s, _) -> i = id && s = stream)
    |> List.map (fun (_, _, d) -> d)
    |> String.concat ""
  in
  let start_ok argv ?(env = []) ?(stdin = false) ?output_file () =
    match driver_start drv ~argv ~cwd:"/" ~env ~stdin ?output_file () with
    | Ok (id, pid) -> (id, pid)
    | Error m -> failwith ("start: " ^ m)
  in
  let id1, pid1 = start_ok [ "/bin/echo"; "hi there" ] () in
  factb "echo.pid_pos" (pid1 > 0);
  fact "echo.exit"
    (match driver_wait_exit drv id1 with
     | Some j -> exit_show j
     | None -> "none");
  fact "echo.output" (hex (driver_output drv id1));
  fact "echo.events" (hex (out_concat id1 "stdout"));
  let ev_before = List.length !outputs in
  factb "attach.ret" (driver_attach drv id1);
  Thread.delay 0.2;
  facti "attach.new_events" (List.length !outputs - ev_before);
  fact "attach.output" (hex (driver_output drv id1));
  let id2, _ = start_ok [ "/bin/cat" ] ~stdin:true () in
  fact "cat.stdin"
    (match driver_stdin drv id2 (Some "abc\n") with
     | Ok () -> "ok"
     | Error m -> "err:" ^ m);
  factb "cat.output_seen"
    (wait_until (fun () -> driver_output drv id2 = "abc\n"));
  fact "cat.stdin_close"
    (match driver_stdin drv id2 None with
     | Ok () -> "ok"
     | Error m -> "err:" ^ m);
  fact "cat.exit"
    (match driver_wait_exit drv id2 with
     | Some j -> exit_show j
     | None -> "none");
  let id3, _ = start_ok [ "/bin/cat" ] ~stdin:true () in
  fact "stdin.big"
    (match driver_stdin drv id3 (Some (repeat 'a' 65537)) with
     | Ok () -> "ok"
     | Error m -> "err:" ^ m);
  fact "stdin.unknown"
    (match driver_stdin drv "nope-id" (Some "x") with
     | Ok () -> "ok"
     | Error m -> "err:" ^ m);
  factb "kill.term" (driver_kill drv id3 "SIGTERM");
  fact "cat3.exit"
    (match driver_wait_exit drv id3 with
     | Some j -> exit_show j
     | None -> "none");
  (match driver_start drv ~argv:[ "/nonexistent-prog" ] ~cwd:"/" () with
   | Error m -> fact "start.missing" m
   | Ok _ -> fact "start.missing" "ok");
  (match driver_start drv ~argv:[] ~cwd:"/" () with
   | Error m -> fact "start.empty" m
   | Ok _ -> fact "start.empty" "ok");
  (match
     driver_start drv ~argv:[ "/bin/echo"; "x" ] ~cwd:"/nonexistent-dir" ()
   with
   | Error m -> fact "start.badcwd" m
   | Ok _ -> fact "start.badcwd" "ok");
  let noexec = Filename.concat dir "noexec.sh" in
  let oc = open_out noexec in
  output_string oc "echo hi\n";
  close_out oc;
  Unix.chmod noexec 0o644;
  (match driver_start drv ~argv:[ noexec ] ~cwd:"/" () with
   | Error m -> fact "start.noexec" m
   | Ok _ -> fact "start.noexec" "ok");
  let id4, _ = start_ok [ "/bin/sleep"; "30" ] () in
  factb "kill.badsignal" (driver_kill drv id4 "SIGHUP");
  factb "kill.kill" (driver_kill drv id4 "SIGKILL");
  fact "sleep.exit"
    (match driver_wait_exit drv id4 with
     | Some j -> exit_show j
     | None -> "none");
  factb "kill.unknown" (driver_kill drv "nope-id" "SIGTERM");
  Thread.delay 0.2;
  facti "lost.count_after_unknown_kill" (List.length !losts);
  let id5, _ =
    start_ok [ "/usr/bin/printenv"; "ML_TEST_VAR" ]
      ~env:[ ("ML_TEST_VAR", "v123") ] ()
  in
  fact "env.exit"
    (match driver_wait_exit drv id5 with
     | Some j -> exit_show j
     | None -> "none");
  fact "env.output" (hex (driver_output drv id5));
  let ofile = Filename.concat dir "out.txt" in
  let id6, _ =
    start_ok [ "/bin/echo"; "file-out" ] ~output_file:ofile ()
  in
  ignore (driver_wait_exit drv id6);
  fact "output_file.content"
    (let ic = open_in_bin ofile in
     let s = really_input_string ic (in_channel_length ic) in
     close_in ic;
     hex s);
  driver_release drv id1;
  fact "release.wait_exit"
    (match driver_wait_exit drv id1 with Some _ -> "some" | None -> "none");
  (* lost: resume same instance, process listed *)
  let id7, pid7 = start_ok [ "/bin/sleep"; "30" ] () in
  let lost_before = List.length !losts in
  sp_disconnect sp;
  factb "resume.conn_dead" (wait_until (fun () -> not sp.sp_conn.alive));
  let listed7 =
    Json.Array
      [
        Json.Object
          [
            ("id", Json.String id7);
            ("pid", Json.Number (string_of_int pid7));
            ("state", Json.String "running");
          ];
      ]
  in
  let sp2 =
    serve_on sp.sp_reg sp.sp_home sp.sp_wid ~protocol:4
      ~capabilities:[ "output-file" ] ~instance:"inst-1" ~processes:listed7 ()
  in
  Thread.delay 0.2;
  facti "resume.lost_delta" (List.length !losts - lost_before);
  factb "resume.kill" (driver_kill drv id7 "SIGTERM");
  (* the exit thread reports through the pre-disconnect worker, so
     attach only after the worker recorded the exit: attach then
     re-sends it over the live connection *)
  factb "resume.exit_wait"
    (wait_until
       (fun () ->
         match Hashtbl.find_opt worker_processes id7 with
         | Some wp -> wp.wp_exit <> None
         | None -> false));
  factb "resume.attach" (driver_attach drv id7);
  fact "resume.exit"
    (match driver_wait_exit drv id7 with
     | Some j -> exit_show j
     | None -> "none");
  (* lost: missing *)
  let id8, _ = start_ok [ "/bin/sleep"; "30" ] () in
  sp_disconnect sp2;
  factb "missing.conn_dead" (wait_until (fun () -> not sp2.sp_conn.alive));
  let sp3 =
    serve_on sp.sp_reg sp.sp_home sp.sp_wid ~protocol:4
      ~capabilities:[ "output-file" ] ~instance:"inst-1"
      ~processes:(Json.Array []) ()
  in
  factb "missing.lost_got" (wait_until (fun () -> List.length !losts > lost_before));
  fact "missing.lost"
    (match !losts with (_, m) :: _ -> m | [] -> "none");
  fact "missing.exit"
    (match driver_wait_exit drv id8 with
     | Some j -> exit_show j
     | None -> "none");
  (* lost: restarted *)
  let id9, pid9 = start_ok [ "/bin/sleep"; "30" ] () in
  sp_disconnect sp3;
  factb "restarted.conn_dead" (wait_until (fun () -> not sp3.sp_conn.alive));
  let listed9 =
    Json.Array
      [
        Json.Object
          [
            ("id", Json.String id9);
            ("pid", Json.Number (string_of_int pid9));
            ("state", Json.String "running");
          ];
      ]
  in
  let sp4 =
    serve_on sp.sp_reg sp.sp_home sp.sp_wid ~protocol:4
      ~capabilities:[ "output-file" ] ~instance:"inst-2" ~processes:listed9 ()
  in
  factb "restarted.lost_got"
    (wait_until (fun () -> List.length !losts > lost_before + 1));
  fact "restarted.lost"
    (match !losts with (_, m) :: _ -> m | [] -> "none");
  (* lost: not-sent (poked pid-less process) *)
  Hashtbl.replace drv.processes "fake-id"
    {
      process_id = "fake-id";
      pid = None;
      started_error = None;
      exit = None;
      delivered = 0;
      output = Buffer.create 16;
    };
  sp_disconnect sp4;
  factb "notsent.conn_dead" (wait_until (fun () -> not sp4.sp_conn.alive));
  let listed_ghost =
    Json.Array
      [
        Json.Object
          [
            ("id", Json.String "ghost-id");
            ("pid", Json.Number "4242");
            ("state", Json.String "running");
          ];
      ]
  in
  let sp5 =
    serve_on sp.sp_reg sp.sp_home sp.sp_wid ~protocol:4
      ~capabilities:[ "output-file" ] ~instance:"inst-2"
      ~processes:listed_ghost ()
  in
  factb "notsent.lost_got"
    (wait_until (fun () -> List.length !losts > lost_before + 2));
  fact "notsent.lost"
    (match !losts with (_, m) :: _ -> m | [] -> "none");
  fact "notsent.exit"
    (match driver_wait_exit drv "fake-id" with
     | Some j -> exit_show j
     | None -> "none");
  Thread.delay 0.2;
  facti "ghost.lost_delta" (List.length !losts - (lost_before + 3));
  sp_disconnect sp5;
  factb "offline.conn_dead" (wait_until (fun () -> not sp5.sp_conn.alive));
  (match driver_start drv ~argv:[ "/bin/echo"; "x" ] ~cwd:"/" () with
   | Error m -> fact "start.offline" m
   | Ok _ -> fact "start.offline" "ok");
  Sys.remove noexec;
  (try Sys.remove ofile with _ -> ());
  Unix.rmdir dir

let case_fs_remote () =
  case "fs_remote";
  let dir = Filename.temp_file "ml-fs" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let sub = Filename.concat dir "sub" in
  Unix.mkdir sub 0o755;
  let write_file path content =
    let oc = open_out_bin path in
    output_string oc content;
    close_out oc
  in
  write_file (Filename.concat sub "file.txt") "content-123";
  write_file (Filename.concat dir "a.txt") "A";
  Unix.symlink (Filename.concat dir "a.txt") (Filename.concat dir "link");
  let big = String.init 70000 (fun i -> Char.chr (i mod 251)) in
  write_file (Filename.concat dir "big.bin") big;
  let exact = String.init 65536 (fun i -> Char.chr (i mod 251)) in
  write_file (Filename.concat dir "exact.bin") exact;
  let sp =
    serve_pair ~protocol:4 ~capabilities:[] ~instance:"inst-1"
      ~processes:(Json.Array []) ()
  in
  let conn = sp.sp_conn in
  let norm msg =
    let dlen = String.length dir in
    let rec go i =
      if i + dlen <= String.length msg then
        if String.sub msg i dlen = dir then
          String.sub msg 0 i ^ "<dir>"
          ^ String.sub msg (i + dlen) (String.length msg - i - dlen)
        else go (i + 1)
      else msg
    in
    go 0
  in
  let err_show = function
    | Ok _ -> "ok"
    | Error e -> e.kind ^ ":" ^ norm e.message
  in
  let stat_show path =
    match fs_stat conn path with
    | Ok j ->
        let t = Option.value (string_field j "type") ~default:"?" in
        Printf.sprintf "%s:%d" t
          (if t = "directory" then 0
           else Option.value (int_field j "size") ~default:(-1))
    | Error e -> e.kind ^ ":" ^ norm e.message
  in
  fact "stat.file" (stat_show (Filename.concat sub "file.txt"));
  fact "stat.dir" (stat_show sub);
  fact "stat.link" (stat_show (Filename.concat dir "link"));
  fact "stat.missing" (stat_show (Filename.concat dir "nope.txt"));
  fact "list"
    (match remote_list conn dir with
     | Ok items ->
         String.concat "," (List.map (fun (n, t) -> n ^ ":" ^ t) items)
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "list.missing"
    (match remote_list conn (Filename.concat dir "nope") with
     | Ok _ -> "ok"
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "read.range"
    (match fs_read conn (Filename.concat sub "file.txt") ~range:(2, 4) () with
     | Ok (_, bytes) -> hex bytes
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "read.beyond"
    (match fs_read conn (Filename.concat sub "file.txt") ~range:(100, 4) () with
     | Ok (_, bytes) -> "ok:" ^ string_of_int (String.length bytes)
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "read.dir"
    (match fs_read conn sub () with
     | Ok _ -> "ok"
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "write.small"
    (err_show (remote_write conn (Filename.concat dir "w.txt") ~mode:"write" "data-1"));
  fact "write.append"
    (err_show (remote_write conn (Filename.concat dir "w.txt") ~mode:"append" "+2"));
  fact "read.written"
    (match fs_read conn (Filename.concat dir "w.txt") () with
     | Ok (_, bytes) -> hex bytes
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "write.big"
    (err_show (remote_write conn (Filename.concat dir "big2.bin") ~mode:"write" big));
  fact "read.big_sha"
    (match remote_read conn (Filename.concat dir "big2.bin") with
     | Ok (_, bytes) -> hex (sha256 bytes)
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "read.exact_sha"
    (match remote_read conn (Filename.concat dir "exact.bin") with
     | Ok (_, bytes) -> hex (sha256 bytes)
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "bulk.range"
    (match bulk_read conn (Filename.concat dir "big.bin") ~range:(100, 50) () with
     | Ok (_, bytes) -> hex (sha256 bytes)
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "bulk.missing"
    (match bulk_read conn (Filename.concat dir "nope.bin") () with
     | Ok _ -> "ok"
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "bulkwrite.badpath"
    (err_show
       (bulk_write conn (Filename.concat dir "no-dir/x.bin") ~mode:"write" "zz"));
  fact "mkdir.new"
    (err_show (fs_call conn [ ("call", Json.String "mkdir"); ("path", Json.String (Filename.concat dir "newdir")) ]));
  fact "mkdir.exist"
    (err_show (fs_call conn [ ("call", Json.String "mkdir"); ("path", Json.String (Filename.concat dir "newdir")) ]));
  fact "move.ok"
    (err_show
       (fs_call conn
          [
            ("call", Json.String "move");
            ("from", Json.String (Filename.concat dir "w.txt"));
            ("to", Json.String (Filename.concat dir "moved.txt"));
          ]));
  fact "move.missing"
    (err_show
       (fs_call conn
          [
            ("call", Json.String "move");
            ("from", Json.String (Filename.concat dir "ghost.txt"));
            ("to", Json.String (Filename.concat dir "moved2.txt"));
          ]));
  fact "remove.file"
    (err_show (fs_call conn [ ("call", Json.String "remove"); ("path", Json.String (Filename.concat dir "moved.txt")) ]));
  fact "remove.nonempty"
    (err_show (fs_call conn [ ("call", Json.String "remove"); ("path", Json.String sub) ]));
  fact "remove.missing"
    (err_show (fs_call conn [ ("call", Json.String "remove"); ("path", Json.String (Filename.concat dir "ghost.txt")) ]));
  fact "remove.emptydir"
    (err_show (fs_call conn [ ("call", Json.String "remove"); ("path", Json.String (Filename.concat dir "newdir")) ]));
  fact "update"
    (match remote_update conn ~version:"9.9" ~mode:(Some "check") with
     | Some reply -> Json.to_string reply
     | None -> "none");
  sp_disconnect sp;
  let sp3 =
    serve_pair ~protocol:3 ~capabilities:[] ~instance:"inst-3"
      ~processes:(Json.Array []) ()
  in
  fact "nm.bulk"
    (match bulk_read sp3.sp_conn (Filename.concat dir "a.txt") () with
     | Ok _ -> "ok"
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "nm.remote_read"
    (match remote_read sp3.sp_conn (Filename.concat dir "big.bin") with
     | Ok (_, bytes) -> hex (sha256 bytes)
     | Error e -> e.kind ^ ":" ^ norm e.message);
  fact "nm.remote_write_big"
    (err_show (remote_write sp3.sp_conn (Filename.concat dir "big3.bin") ~mode:"write" big));
  fact "nm.read_big3"
    (match remote_read sp3.sp_conn (Filename.concat dir "big3.bin") with
     | Ok (_, bytes) -> hex (sha256 bytes)
     | Error e -> e.kind ^ ":" ^ norm e.message);
  sp_disconnect sp3;
  List.iter
    (fun f -> try Sys.remove (Filename.concat dir f) with _ -> ())
    [ "a.txt"; "link"; "big.bin"; "exact.bin"; "big2.bin"; "big3.bin" ];
  Sys.remove (Filename.concat sub "file.txt");
  Unix.rmdir sub;
  Unix.rmdir dir

(* ---- Group F: resumable / peer / ws ---- *)

let attempt_unit f =
  try
    f ();
    "ok"
  with
  | Refused -> "refused"
  | Closed -> "closed"
  | Unix.Unix_error (e, fn, _) -> "unix:" ^ Unix.error_message e ^ ":" ^ fn
  | exn -> "exn:" ^ Printexc.to_string exn

let jset json k v =
  match json with
  | Json.Object fs ->
      Json.Object ((k, v) :: List.filter (fun (k2, _) -> k2 <> k) fs)
  | _ -> json

let jdel json k =
  match json with
  | Json.Object fs -> Json.Object (List.filter (fun (k2, _) -> k2 <> k) fs)
  | _ -> json

let jset2 json k1 k2 v =
  match Json.find k1 json with
  | Some sub -> jset json k1 (jset sub k2 v)
  | None -> json

let jset3 json k1 k2 k3 v =
  match Json.find k1 json with
  | Some sub -> jset json k1 (jset2 sub k2 k3 v)
  | None -> json

let mux_show = function
  | None -> "nomux"
  | Some m ->
      Printf.sprintf "%d,%d,%d,%d,%d,%d,%d,%s" m.Mux.cs m.Mux.cr m.Mux.cc
        m.Mux.cw m.Mux.nc m.Mux.lr m.Mux.mb
        (if m.Mux.ps then "true" else "false")

let resumable_show = function
  | None -> "none"
  | Some st ->
      Printf.sprintf "%s:%d:%s:%Ld:%Ld:%s" st.res_machine
        st.res_hello.protocol
        (match st.res_key with
         | Some k -> string_of_int (String.length k)
         | None -> "none")
        st.res_transport.Noise.send_nonce st.res_transport.Noise.receive_nonce
        (mux_show st.mux_state)

let case_resumable () =
  case "resumable";
  let cipher_json key nonce =
    Json.Object
      [ ("key", Json.String (base64url_encode key));
        ("nonce", Json.String nonce) ]
  in
  let muxj =
    Json.Object
      [ ("cs", Json.Number "262144"); ("cr", Json.Number "524288");
        ("cc", Json.Number "0"); ("cw", Json.Number "524288");
        ("nc", Json.Number "2"); ("lr", Json.Number "0");
        ("mb", Json.Number "65514"); ("ps", Json.Bool true) ]
  in
  let hello4 =
    hello_json ~protocol:4 ~os:"linux" ~arch:"x64" ~home:"/home"
      ~instance:"inst-r" ()
  in
  let base =
    Json.Object
      [ ("machine", Json.String "w-one"); ("hello", hello4);
        ("key", Json.String (repeat 'k' 32));
        ( "transport",
          Json.Object
            [ ("send", cipher_json (repeat '\017' 32) "5");
              ("receive", cipher_json (repeat '\034' 32) "7") ] );
        ("mux", muxj) ]
  in
  fact "parse.valid" (resumable_show (parse_resumable base));
  fact "parse.notransport"
    (resumable_show (parse_resumable (jdel base "transport")));
  fact "parse.badnonce"
    (resumable_show
       (parse_resumable
          (jset3 base "transport" "send" "nonce" (Json.String "abc"))));
  fact "parse.negnonce"
    (resumable_show
       (parse_resumable
          (jset3 base "transport" "send" "nonce" (Json.String "-5"))));
  fact "parse.shortkey"
    (resumable_show
       (parse_resumable
          (jset3 base "transport" "send" "key"
             (Json.String (base64url_encode (repeat 's' 16))))));
  fact "parse.cw100"
    (resumable_show
       (parse_resumable (jset2 base "mux" "cw" (Json.Number "100"))));
  fact "parse.mb512"
    (resumable_show
       (parse_resumable (jset2 base "mux" "mb" (Json.Number "512"))));
  fact "parse.nc1"
    (resumable_show
       (parse_resumable (jset2 base "mux" "nc" (Json.Number "1"))));
  fact "parse.psstr"
    (resumable_show
       (parse_resumable (jset2 base "mux" "ps" (Json.String "yes"))));
  fact "parse.hello9"
    (resumable_show
       (parse_resumable
          (jset base "hello"
             (hello_json ~protocol:9 ~os:"linux" ~arch:"x64" ~home:"/home"
                ~instance:"inst-r" ()))));
  fact "parse.nomux" (resumable_show (parse_resumable (jdel base "mux")));
  let st =
    match parse_resumable base with Some s -> s | None -> failwith "base"
  in
  fact "attach.roundtrip"
    (resumable_show (parse_attachment (attachment_json st)));
  fact "attach.v2"
    (resumable_show
       (parse_attachment (jset (attachment_json st) "v" (Json.Number "2"))));
  fact "attach.nov" (resumable_show (parse_attachment (resumable_json st)));
  fact "json.roundtrip" (resumable_show (parse_resumable (resumable_json st)));
  factb "claim.first" (claim_socket ~state_id:"st-f" ~socket_id:"s1");
  factb "claim.again" (claim_socket ~state_id:"st-f" ~socket_id:"s1");
  factb "claim.other_sock" (claim_socket ~state_id:"st-f" ~socket_id:"s2");
  release_socket ~state_id:"st-f" ~socket_id:"s1";
  factb "claim.after_release" (claim_socket ~state_id:"st-f" ~socket_id:"s1");
  factb "claim.other_state" (claim_socket ~state_id:"st-g" ~socket_id:"s1");
  (* live persist capture *)
  let home_id =
    match identity_of_seed (fixed_priv 31) with
    | Some i -> i
    | None -> failwith "home"
  in
  let worker_id =
    match identity_of_seed (fixed_priv 32) with
    | Some i -> i
    | None -> failwith "worker"
  in
  let reg = make_registry home_id in
  Hashtbl.replace reg.machines "w-one"
    { name = "w-one"; key = Some worker_id.public_key; invitation = None;
      connection = None; refused = None };
  let ca, cb, ab, ba = carrier_pair () in
  let last = ref None in
  let conn_ref = ref None in
  let _th =
    Thread.create
      (fun () ->
        try
          conn_ref :=
            Some
              (serve
                 ~persist:(fun s ->
                   match s with Some v -> last := Some v | None -> ())
                 reg ca)
        with _ -> ())
      ()
  in
  let worker =
    worker_connect_mux cb ~home:home_id.public_key ~identity:worker_id
      ~hello:hello4 ()
  in
  ignore (wait_until (fun () -> !conn_ref <> None));
  let conn = match !conn_ref with Some c -> c | None -> failwith "serve" in
  let _fs =
    Thread.create
      (fun () ->
        worker_serve_fs worker ~on_message:(fun json ->
            if string_field json "type" = Some "ping" then
              worker_send worker
                (Json.Object [ ("type", Json.String "pong") ])))
      ()
  in
  send_message conn (Json.Object [ ("type", Json.String "ping") ]);
  factb "live.pong" (wait_until (fun () -> not (Queue.is_empty conn.inbox)));
  Thread.delay 0.3;
  (match !last with
   | None -> fact "live.state" "none"
   | Some s ->
       fact "live.machine" s.res_machine;
       factb "live.key_eq" (s.res_key = Some worker_id.public_key);
       fact "live.nonces"
         (Printf.sprintf "%Ld,%Ld" s.res_transport.Noise.send_nonce
            s.res_transport.Noise.receive_nonce);
       fact "live.mux" (mux_show s.mux_state);
       fact "live.parse" (resumable_show (parse_resumable (resumable_json s))));
  chan_close ab;
  chan_close ba;
  (* manual resume flow *)
  let ti, tr = transport_pair () in
  let snap =
    match Noise.transport_snapshot tr with
    | Ok s -> s
    | Error _ -> failwith "snap"
  in
  let hello_r =
    match
      parse_hello
        (Json.to_string
           (hello_json ~protocol:4 ~os:"linux" ~arch:"x64" ~home:"/home"
              ~instance:"inst-resume" ()))
    with
    | Ok h -> h
    | Error _ -> failwith "hello"
  in
  let quiet_home =
    { Mux.cs = 524288; cr = 524288; cc = 0; cw = 524288; nc = 3; lr = 0;
      mb = 65514; ps = true }
  in
  let quiet_worker = { quiet_home with Mux.nc = 2 } in
  let state =
    { res_machine = "w-one"; res_hello = hello_r;
      res_key = Some worker_id.public_key; res_transport = snap;
      mux_state = Some quiet_home }
  in
  let reg2 = make_registry home_id in
  Hashtbl.replace reg2.machines "w-one"
    { name = "w-one"; key = Some worker_id.public_key; invitation = None;
      connection = None; refused = None };
  let ca2, cb2, ab2, ba2 = carrier_pair () in
  let worker2 = make_worker "w-one" cb2 (make_ciphers ti) in
  let mux2 =
    Mux.open_session cb2 worker2.ciphers ~role:Mux.Worker
      ~initial_state:quiet_worker
      ~on_control:(fun bytes ->
        Mutex.lock worker2.control_mutex;
        Queue.add bytes worker2.control_inbox;
        Condition.signal worker2.control_condition;
        Mutex.unlock worker2.control_mutex)
      ~on_open:worker_bulk_open ()
  in
  worker2.worker_mux <- Some mux2;
  let ping_seen = ref false in
  let _fs2 =
    Thread.create
      (fun () ->
        worker_serve_fs worker2 ~on_message:(fun json ->
            if string_field json "type" = Some "ping" then begin
              ping_seen := true;
              worker_send worker2
                (Json.Object [ ("type", Json.String "pong") ])
            end))
      ()
  in
  let conn2 = resume reg2 ca2 state in
  factb "resume.alive" conn2.alive;
  send_message conn2 (Json.Object [ ("type", Json.String "ping") ]);
  factb "resume.ping" (wait_until (fun () -> !ping_seen));
  factb "resume.pong" (wait_until (fun () -> not (Queue.is_empty conn2.inbox)));
  let dir = Filename.temp_file "ml-resume" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let fpath = Filename.concat dir "resume.txt" in
  let oc = open_out_bin fpath in
  output_string oc "hello";
  close_out oc;
  fact "resume.fs"
    (match fs_stat conn2 fpath with
     | Ok j ->
         Printf.sprintf "%s:%d"
           (Option.value (string_field j "type") ~default:"?")
           (Option.value (int_field j "size") ~default:(-1))
     | Error e -> e.kind ^ ":" ^ e.message);
  Sys.remove fpath;
  Unix.rmdir dir;
  let ca3, _cb3, ab3, ba3 = carrier_pair () in
  fact "resume.nomux"
    (attempt_unit (fun () ->
         ignore (resume reg2 ca3 { state with mux_state = None })));
  let ca4, _cb4, ab4, ba4 = carrier_pair () in
  fact "resume.badkey"
    (attempt_unit (fun () ->
         ignore
           (resume reg2 ca4
              { state with
                res_transport =
                  { snap with Noise.send_key = repeat 'x' 16 } })));
  chan_close ab2;
  chan_close ba2;
  chan_close ab3;
  chan_close ba3;
  chan_close ab4;
  chan_close ba4

let peer_show = function
  | Ok link -> "ok:" ^ string_of_int (String.length link)
  | Error (Peer_failed m) -> "failed:" ^ m
  | Error (Peer_not_sent m) -> "not_sent:" ^ m
  | Error (Peer_unknown m) -> "unknown:" ^ m

let case_peer () =
  case "peer";
  let peer_log = ref [] in
  let hook_fail = ref false in
  let record json =
    peer_log :=
      ( Option.value (string_field json "type") ~default:"",
        Option.value (string_field json "link") ~default:"",
        Option.value (string_field json "key") ~default:"",
        Option.value (string_field json "token") ~default:"",
        Option.value (int_field json "port") ~default:(-1) )
      :: !peer_log
  in
  worker_peer_hook :=
    (fun json ->
      record json;
      let req =
        match Json.find "req" json with Some r -> [ ("req", r) ] | None -> []
      in
      if !hook_fail then
        Some
          (Json.Object
             (("type", Json.String "peer") :: req
              @ [ ("ok", Json.Bool false);
                  ("message", Json.String "no iroh") ]))
      else
        Some
          (Json.Object
             (("type", Json.String "peer") :: req @ [ ("ok", Json.Bool true) ])));
  let home_id =
    match identity_of_seed (fixed_priv 31) with
    | Some i -> i
    | None -> failwith "home"
  in
  let a_id =
    match identity_of_seed (fixed_priv 32) with
    | Some i -> i
    | None -> failwith "a"
  in
  let b_id =
    match identity_of_seed (fixed_priv 33) with
    | Some i -> i
    | None -> failwith "b"
  in
  let reg = make_registry home_id in
  let entry name key =
    Hashtbl.replace reg.machines name
      { name; key; invitation = None; connection = None; refused = None }
  in
  entry "a-one" (Some a_id.public_key);
  entry "b-one" (Some b_id.public_key);
  entry "c-one" None;
  let sp_a =
    serve_on reg home_id a_id ~protocol:4 ~capabilities:[] ~instance:"inst-a"
      ~processes:(Json.Array []) ()
  in
  let sp_b =
    serve_on reg home_id b_id ~protocol:4 ~capabilities:[] ~instance:"inst-b"
      ~processes:(Json.Array []) ()
  in
  let r1 = peer_link reg "a-one" "b-one" in
  fact "link.ok" (peer_show r1);
  let link1 = match r1 with Ok l -> l | Error _ -> "" in
  factb "link.again_eq" (peer_link reg "a-one" "b-one" = Ok link1);
  factb "link.accept_key"
    (List.exists
       (fun (t, _, k, _, _) -> t = "peer-accept" && k = a_id.public_key)
       !peer_log);
  factb "link.connect_key"
    (List.exists
       (fun (t, _, k, _, _) -> t = "peer-connect" && k = b_id.public_key)
       !peer_log);
  let rf = forward reg ~from:("a-one", 8080) ~to_:("b-one", 9090) in
  fact "fwd.ok" (peer_show rf);
  let fid = match rf with Ok l -> l | Error _ -> "" in
  facti "fwd.active" (active_forwards reg);
  factb "fwd.allow_port"
    (List.exists (fun (t, _, _, _, p) -> t = "peer-allow" && p = 9090) !peer_log);
  factb "fwd.forward_port"
    (List.exists
       (fun (t, _, _, _, p) -> t = "peer-forward" && p = 8080)
       !peer_log);
  factb "unfwd.ret" (unforward reg fid);
  facti "unfwd.active" (active_forwards reg);
  factb "unfwd.again" (unforward reg fid);
  factb "unfwd.revokes_wait"
    (wait_until
       (fun () ->
         List.length
           (List.filter (fun (t, _, _, _, _) -> t = "peer-revoke") !peer_log)
         >= 2));
  facti "unfwd.revokes"
    (List.length
       (List.filter (fun (t, _, _, _, _) -> t = "peer-revoke") !peer_log));
  fact "link.same" (peer_show (peer_link reg "a-one" "a-one"));
  fact "link.unknown" (peer_show (peer_link reg "a-one" "ghost"));
  fact "link.unpaired" (peer_show (peer_link reg "a-one" "c-one"));
  worker_send sp_b.sp_worker
    (Json.Object
       [ ("type", Json.String "peer-closed"); ("link", Json.String link1) ]);
  factb "link.closed_removed"
    (wait_until
       (fun () ->
         match connection_of reg "b-one" with
         | Some c -> not (Hashtbl.mem c.links link1)
         | None -> false));
  hook_fail := true;
  fact "link.fail" (peer_show (peer_link reg "a-one" "b-one"));
  facti "link.fail_closes"
    (List.length
       (List.filter
          (fun (t, l, _, _, _) -> t = "peer-close" && l <> link1)
          !peer_log));
  hook_fail := false;
  let r3 = peer_link reg "a-one" "b-one" in
  fact "link.reopen" (peer_show r3);
  factb "link.reopen_new"
    (match r3 with Ok l -> l <> link1 | Error _ -> false);
  sp_disconnect sp_b;
  factb "link.offline_wait"
    (wait_until (fun () -> connection_of reg "b-one" = None));
  fact "link.offline" (peer_show (peer_link reg "a-one" "b-one"));
  peer_revoke reg "a-one" "tok-9";
  factb "revoke.direct"
    (wait_until
       (fun () ->
         List.exists
           (fun (t, _, _, tok, _) -> t = "peer-revoke" && tok = "tok-9")
           !peer_log));
  worker_peer_hook := (fun _ -> None);
  sp_disconnect sp_a

let ws_frame ?(fin = true) ?mask opcode payload =
  let len = String.length payload in
  let b = Buffer.create (len + 14) in
  Buffer.add_char b (Char.chr ((if fin then 0x80 else 0) lor opcode));
  let mask_bit = match mask with Some _ -> 0x80 | None -> 0 in
  if len < 126 then Buffer.add_char b (Char.chr (mask_bit lor len))
  else if len <= 0xffff then begin
    Buffer.add_char b (Char.chr (mask_bit lor 126));
    Buffer.add_char b (Char.chr (len lsr 8));
    Buffer.add_char b (Char.chr (len land 0xff))
  end
  else begin
    Buffer.add_char b (Char.chr (mask_bit lor 127));
    for i = 7 downto 0 do
      Buffer.add_char b (Char.chr ((len lsr (i * 8)) land 0xff))
    done
  end;
  (match mask with
   | Some m ->
       Buffer.add_string b m;
       Buffer.add_string b
         (String.mapi
            (fun i c -> Char.chr (Char.code c lxor Char.code m.[i mod 4]))
            payload)
   | None -> Buffer.add_string b payload);
  Buffer.contents b

let ws_read_avail fd =
  Thread.delay 0.05;
  Unix.set_nonblock fd;
  let buf = Bytes.create 8192 in
  let r =
    try
      let n = Unix.read fd buf 0 8192 in
      Bytes.sub_string buf 0 n
    with Unix.Unix_error (Unix.EAGAIN, _, _) -> ""
  in
  Unix.clear_nonblock fd;
  r

let ws_state_of fd =
  { fd; mask_outgoing = false; buffer = ""; send_mutex = Mutex.create ();
    closed = false }

let ws_recv_show st =
  match ws_receive st with Some s -> "ok:" ^ hex s | None -> "none"

let ws_close_show st fd =
  Printf.sprintf "%s:%s"
    (if st.closed then "true" else "false")
    (hex (ws_read_avail fd))

let find_sub s needle =
  let n = String.length s and m = String.length needle in
  let rec go i =
    if i + m > n then -1
    else if String.sub s i m = needle then i
    else go (i + 1)
  in
  go 0

let read_head_fd fd =
  let buf = Buffer.create 1024 in
  let chunk = Bytes.create 1024 in
  let rec go () =
    let s = Buffer.contents buf in
    if find_sub s "\r\n\r\n" >= 0 then s
    else
      let n = Unix.read fd chunk 0 1024 in
      if n = 0 then s
      else begin
        Buffer.add_subbytes buf chunk 0 n;
        go ()
      end
  in
  go ()

let case_ws () =
  case "ws";
  fact "accept" (ws_accept_key "dGhlIHNhbXBsZSBub25jZQ==");
  let req ?(method_ = "GET") headers =
    { Http_server.method_; path = "/"; query = []; headers; body = "" }
  in
  let ok_headers =
    [ ("upgrade", "websocket"); ("connection", "Upgrade");
      ("sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ==") ]
  in
  factb "upgrade.ok" (is_websocket_upgrade (req ok_headers));
  factb "upgrade.post"
    (is_websocket_upgrade (req ~method_:"POST" ok_headers));
  factb "upgrade.nokey"
    (is_websocket_upgrade
       (req [ ("upgrade", "websocket"); ("connection", "Upgrade") ]));
  factb "upgrade.badupgrade"
    (is_websocket_upgrade
       (req
          [ ("upgrade", "h2c"); ("connection", "Upgrade");
            ("sec-websocket-key", "x") ]));
  factb "upgrade.badconn"
    (is_websocket_upgrade
       (req
          [ ("upgrade", "websocket"); ("connection", "keep-alive");
            ("sec-websocket-key", "x") ]));
  factb "upgrade.ci"
    (is_websocket_upgrade
       (req
          [ ("upgrade", "WebSocket"); ("connection", "keep-alive, Upgrade");
            ("sec-websocket-key", "x") ]));
  fact "consts" (Printf.sprintf "%d,%d,%d" close_code min_frame max_frame);
  let payload20 = "0123456789abcdefghij" in
  let pair () = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b (ws_frame 2 payload20);
  fact "bin20.recv" (ws_recv_show st);
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b (ws_frame 2 "0123456789abcde");
  fact "short.recv" (ws_recv_show st);
  fact "short.close" (ws_close_show st b);
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b (ws_frame 1 payload20);
  fact "text.recv" (ws_recv_show st);
  fact "text.close" (ws_close_show st b);
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b (ws_frame 9 "ping" ^ ws_frame 2 payload20);
  fact "ping.recv" (ws_recv_show st);
  fact "ping.pong" (hex (ws_read_avail b));
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b (ws_frame 10 "zz" ^ ws_frame 2 payload20);
  fact "pongskip.recv" (ws_recv_show st);
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b
    (ws_frame ~fin:false 2 payload20 ^ ws_frame 0 payload20);
  fact "frag.recv" (ws_recv_show st);
  fact "frag.close" (ws_close_show st b);
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b (String.sub (ws_frame 2 (repeat 'x' 65536)) 0 10);
  fact "oversize.recv" (ws_recv_show st);
  fact "oversize.close" (ws_close_show st b);
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b (ws_frame ~mask:"\001\002\003\004" 2 payload20);
  fact "masked.recv" (ws_recv_show st);
  let a, b = pair () in
  let st = ws_state_of a in
  let payload300 = String.init 300 (fun i -> Char.chr (i mod 251)) in
  Http_server.write_all b (ws_frame 2 payload300);
  fact "len300.recv"
    (match ws_receive st with
     | Some s -> Printf.sprintf "%d:%s" (String.length s) (hex (sha256 s))
     | None -> "none");
  let a, b = pair () in
  let st = ws_state_of a in
  Http_server.write_all b "\x82";
  Unix.close b;
  fact "eofmid.recv" (ws_recv_show st);
  factb "eofmid.closed" st.closed;
  let a, b = pair () in
  let st = ws_state_of a in
  let carrier = ws_carrier st in
  carrier.send payload20;
  fact "carrier.frame" (hex (ws_read_avail b));
  fact "carrier.oversize"
    (attempt_unit (fun () -> carrier.send (repeat 'x' 65536)));
  let a, b = pair () in
  fact "server.ok"
    (match ws_server_carrier a (req ok_headers) with
     | Some _ -> "some"
     | None -> "none");
  fact "server.response" (hex (ws_read_avail b));
  let a, _b = pair () in
  fact "server.missing"
    (match
       ws_server_carrier a
         (req [ ("upgrade", "websocket"); ("connection", "Upgrade") ])
     with
     | Some _ -> "some"
     | None -> "none");
  let a, _b = pair () in
  Unix.close a;
  fact "server.writefail"
    (attempt_unit (fun () -> ignore (ws_server_carrier a (req ok_headers))));
  (* client carrier over a local TCP server *)
  let tcp_serve respond =
    let srv = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt srv Unix.SO_REUSEADDR true;
    Unix.bind srv (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
    Unix.listen srv 1;
    let port =
      match Unix.getsockname srv with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    let req_ref = ref "" in
    let sent_ref = ref "" in
    let th =
      Thread.create
        (fun () ->
          (try
             let fd, _ = Unix.accept srv in
             req_ref := read_head_fd fd;
             respond fd sent_ref;
             (try Unix.close fd with _ -> ())
           with _ -> ());
          try Unix.close srv with _ -> ())
        ()
    in
    (port, req_ref, sent_ref, th)
  in
  let port, req_ref, sent_ref, th =
    tcp_serve (fun fd sent_ref ->
        Http_server.write_all fd
          ("HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\
            Connection: Upgrade\r\nSec-WebSocket-Accept: x\r\n\r\n"
           ^ ws_frame 2 payload20);
        let buf = Bytes.create 26 in
        let rec fill o =
          if o < 26 then
            let n = Unix.read fd buf o (26 - o) in
            if n > 0 then fill (o + n)
        in
        fill 0;
        sent_ref := Bytes.to_string buf)
  in
  let carrier = ws_client_carrier ~host:"127.0.0.1" ~port ~path:"/link" in
  fact "client.recv"
    (match carrier.receive () with
     | Some s -> "ok:" ^ hex s
     | None -> "none");
  carrier.send "ABCDEFGHIJKLMNOPQRST";
  factb "client.sent_wait"
    (wait_until (fun () -> String.length !sent_ref = 26));
  Thread.join th;
  fact "client.reqline"
    (let s = !req_ref in
     let i = find_sub s "\r" in
     if i >= 0 then String.sub s 0 i else s);
  facti "client.keylen"
    (let s = !req_ref in
     let i = find_sub s "Sec-WebSocket-Key: " in
     if i < 0 then -1
     else
       let start = i + 19 in
       let j = find_sub (String.sub s start (String.length s - start)) "\r" in
       let key = String.sub s start j in
       match base64_decode key with Some d -> String.length d | None -> -2);
  factb "client.sent_masked"
    (String.length !sent_ref = 26
     && Char.code (!sent_ref).[1] land 0x80 <> 0);
  fact "client.sent_payload"
    (if String.length !sent_ref = 26 then
       let m = String.sub !sent_ref 2 4 in
       hex
         (String.mapi
            (fun i c -> Char.chr (Char.code c lxor Char.code m.[i mod 4]))
            (String.sub !sent_ref 6 20))
     else "none");
  let port2, _r2, _s2, th2 =
    tcp_serve (fun fd _ ->
        Http_server.write_all fd "HTTP/1.1 403 Forbidden\r\n\r\n")
  in
  fact "client.403"
    (attempt_unit (fun () ->
         ignore (ws_client_carrier ~host:"127.0.0.1" ~port:port2 ~path:"/link")));
  Thread.join th2;
  let srv = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind srv (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", 0));
  Unix.listen srv 1;
  let dead_port =
    match Unix.getsockname srv with Unix.ADDR_INET (_, p) -> p | _ -> 0
  in
  Unix.close srv;
  fact "client.refused"
    (try
       ignore
         (ws_client_carrier ~host:"127.0.0.1" ~port:dead_port ~path:"/link");
       "ok"
     with
     | Unix.Unix_error (Unix.ECONNREFUSED, _, _) -> "econnrefused"
     | exn -> "exn:" ^ Printexc.to_string exn);
  (* worker_connect_mux: first frame must be mux SETTINGS *)
  let home_id =
    match identity_of_seed (fixed_priv 31) with
    | Some i -> i
    | None -> failwith "home"
  in
  let worker_id =
    match identity_of_seed (fixed_priv 32) with
    | Some i -> i
    | None -> failwith "worker"
  in
  let hello4 =
    hello_json ~protocol:4 ~os:"linux" ~arch:"x64" ~home:"/home"
      ~instance:"inst-ws" ()
  in
  let ca, cb, ab, ba = carrier_pair () in
  let th =
    Thread.create
      (fun () ->
        try
          let _m, _k, c =
            accept_handshake ca ~identity:home_id
              ~authenticate:(fun ~key:_ ~has_secret:_ ~secret:_ -> Some "w-one")
              ()
          in
          ignore (read_frames ca c);
          write_frames ca c "{\"type\":\"ping\"}"
        with _ -> ())
      ()
  in
  fact "mux.first"
    (attempt_unit (fun () ->
         ignore
           (worker_connect_mux cb ~home:home_id.public_key
              ~identity:worker_id ~hello:hello4 ())));
  chan_close ab;
  chan_close ba;
  Thread.join th

let () =
  case_b64url ();
  case_b64 ();
  case_sha ();
  case_aesgcm ();
  case_ed25519 ();
  case_x25519 ();
  case_join ();
  case_uuid_int ();
  case_noise_cipher ();
  case_noise_snapshot ();
  case_noise_handshake ();
  case_frames ();
  case_link ();
  case_hello ();
  case_mux_codec ();
  case_mux_session ();
  case_mux_budget ();
  case_mux_snapshot ();
  case_registry ();
  case_attach_db ();
  case_conn_rpc ();
  case_driver_worker ();
  case_fs_remote ();
  case_resumable ();
  case_peer ();
  case_ws ();
  Printf.printf "END\n%!"
