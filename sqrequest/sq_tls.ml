(* sqrequest TLS client — pure OCaml, Bun-shaped ClientHello.
   TLS 1.3 primary; TLS 1.2 ECDHE+AEAD fallback when the server
   does not negotiate 1.3 (no CBC, no static RSA).
   Replaces the Bun fetch host's TLS stack (0.1.13: no Bun installed).
   Fingerprint shape measured from Bun 1.4.4 (docs/OCAML-FETCH.md,
   docs/SQPROBE.md): 17 ciphers, extensions
   0,23,65281,10,11,35,16,5,13,18,51,45,43, groups 4588/29/23/24,
   key_share X25519MLKEM768 + X25519, ALPN http/1.1 only.
   Crypto primitives are bear's ocaml-sci components vendored beside
   this file (bear_mlkem, bear_chacha, bear_tls_server for
   SHA-2/X25519/AES-GCM/HKDF/X.509). Not constant-time throughout
   (same posture as bear's cores); Finished/tag comparisons are
   constant-time. Certificate verification is strict and fails
   loudly: system CA bundle, serverAuth EKU, SAN hostname, validity,
   CertificateVerify signature. No insecure mode.
   PSK session resumption (RFC 8446 4.2.11, psk_dhe_ke only, no
   early data): NewSessionTickets are kept in a bounded in-process
   store keyed by host:port, single-use, so resumption happens on
   the second connection to a host inside the resident sqrequest
   host process. The first ClientHello is byte-shape unchanged
   (Bun does not resume, docs/SQDEBUG.md); only a resumed hello
   appends pre_shared_key as the last extension. SQREQUEST_PSK=0
   disables offering and storing tickets. *)

exception Tls_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Tls_error s)) fmt

let random_bytes n =
  let ic = open_in_bin "/dev/urandom" in
  let b = Bytes.create n in
  really_input ic b 0 n;
  close_in ic;
  Bytes.to_string b

(* ---------- wire helpers ---------- *)

let u16 n =
  String.init 2 (fun i -> Char.chr ((n lsr (8 * (1 - i))) land 0xff))

let u24 n =
  String.init 3 (fun i -> Char.chr ((n lsr (8 * (2 - i))) land 0xff))

let u32 n =
  String.init 4 (fun i -> Char.chr ((n lsr (8 * (3 - i))) land 0xff))

let get32 s i =
  (Char.code s.[i] lsl 24) lor (Char.code s.[i + 1] lsl 16)
  lor (Char.code s.[i + 2] lsl 8) lor Char.code s.[i + 3]

let vec16 s = u16 (String.length s) ^ s
let vec8 s = String.make 1 (Char.chr (String.length s)) ^ s
let list16 xs = vec16 (String.concat "" (List.map u16 xs))
let ext ty body = u16 ty ^ vec16 body
let get16 s i = (Char.code s.[i] lsl 8) lor Char.code s.[i + 1]
let get24 s i =
  (Char.code s.[i] lsl 16) lor (Char.code s.[i + 1] lsl 8)
  lor Char.code s.[i + 2]

let ct_equal a b =
  if String.length a <> String.length b then false
  else begin
    let acc = ref 0 in
    for i = 0 to String.length a - 1 do
      acc := !acc lor (Char.code a.[i] lxor Char.code b.[i])
    done;
    !acc = 0
  end

let bun_ciphers =
  [ 4865; 4866; 4867; 49195; 49199; 49196; 49200; 52393; 52392; 49161;
    49171; 49162; 49172; 156; 157; 47; 53 ]

let bun_groups = [ 4588; 29; 23; 24 ]

let bun_sigalgs =
  [ 1027; 2052; 1025; 1283; 2053; 1281; 2054; 1537; 2055; 1539; 513 ]

(* ---------- key shares ---------- *)

type share = {
  group : int;
  public : string;
  (* server share payload -> shared secret *)
  agree : string -> string;
}

let x25519_base =
  String.make 1 '\x09' ^ String.make 31 '\x00'

let make_x25519_share () =
  let scalar = random_bytes 32 in
  let public = Bear_tls_server.x25519 ~scalar ~u:x25519_base in
  {
    group = 29;
    public;
    agree =
      (fun peer ->
        if String.length peer <> 32 then
          fail "sqrequest: bad X25519 server share";
        let ss = Bear_tls_server.x25519 ~scalar ~u:peer in
        if ct_equal ss (String.make 32 '\x00') then
          fail "sqrequest: X25519 small-order peer key";
        ss);
  }

let make_mlkem_share () =
  let ek, dk =
    Bear_mlkem.keygen ~d:(random_bytes 32) ~z:(random_bytes 32)
  in
  let x = make_x25519_share () in
  {
    group = 4588;
    public = ek ^ x.public;
    agree =
      (fun peer ->
        (* server share: ML-KEM-768 ciphertext (1088) || X25519 (32);
           combiner per draft-ietf-tls-ecdhe-mlkem: ML-KEM secret
           first, then X25519 secret. *)
        if String.length peer <> Bear_mlkem.ct_len + 32 then
          fail "sqrequest: bad X25519MLKEM768 server share";
        let ct = String.sub peer 0 Bear_mlkem.ct_len in
        let xpeer =
          String.sub peer Bear_mlkem.ct_len 32
        in
        let mlkem_ss =
          try Bear_mlkem.decaps ~dk ~ct
          with Invalid_argument msg ->
            fail "sqrequest: ML-KEM decaps failed: %s" msg
        in
        mlkem_ss ^ x.agree xpeer);
  }

let make_p256_share () =
  match
    Bear_tls_server.ecdhe_p256_keypair ~rng:random_bytes
  with
  | None -> fail "sqrequest: P-256 keypair failed"
  | Some (priv, public) ->
      {
        group = 23;
        public;
        agree =
          (fun peer ->
            match Bear_tls_server.ecdhe_p256_shared ~priv peer with
            | Some ss -> ss
            | None -> fail "sqrequest: bad P-256 server share");
      }

let make_p384_share () =
  match
    Bear_tls_server.ecdhe_p384_keypair ~rng:random_bytes
  with
  | None -> fail "sqrequest: P-384 keypair failed"
  | Some (priv, public) ->
      {
        group = 24;
        public;
        agree =
          (fun peer ->
            match Bear_tls_server.ecdhe_p384_shared ~priv peer with
            | Some ss -> ss
            | None -> fail "sqrequest: bad P-384 server share");
      }

let make_share = function
  | 4588 -> make_mlkem_share ()
  | 29 -> make_x25519_share ()
  | 23 -> make_p256_share ()
  | 24 -> make_p384_share ()
  | g -> fail "sqrequest: unsupported key_share group %d" g


(* ---------- PSK session resumption (RFC 8446 4.2.11) ---------- *)

let psk_hash_len cipher = if cipher = 0x1302 then 48 else 32

let psk_hash cipher s =
  if cipher = 0x1302 then Bear_tls_server.sha384 s
  else Bear_tls_server.sha256 s

let hmac cipher key msg =
  let block = if cipher = 0x1302 then 128 else 64 in
  let key =
    if String.length key > block then psk_hash cipher key else key
  in
  let key = key ^ String.make (block - String.length key) '\x00' in
  let xor_pad byte =
    String.map (fun c -> Char.chr (Char.code c lxor byte)) key
  in
  psk_hash cipher (xor_pad 0x5c ^ psk_hash cipher (xor_pad 0x36 ^ msg))

let hkdf_extract cipher salt ikm =
  let salt =
    if salt = "" then String.make (psk_hash_len cipher) '\x00'
    else salt
  in
  hmac cipher salt ikm

let derive_secret cipher secret label transcript_hash =
  Bear_tls_server.hkdf_expand_label ~cipher ~secret ~label
    ~context:transcript_hash ~len:(psk_hash_len cipher)

type ticket = {
  t_identity : string;
  t_psk : string;
  t_cipher : int;
  t_age_add : int;
  t_lifetime : int; (* seconds, capped at 7 days per RFC *)
  t_received : float;
}

(* Bounded store: at most 64 hosts, 4 tickets each, tickets at
   most 8KB. Tickets are single-use (popped when offered). *)
let ticket_store : (string, ticket list) Hashtbl.t = Hashtbl.create 16
let ticket_mutex = Mutex.create ()

let psk_enabled () = Sys.getenv_opt "SQREQUEST_PSK" <> Some "0"

let ticket_key host port = host ^ ":" ^ string_of_int port

let store_ticket host port t =
  if psk_enabled () && String.length t.t_identity <= 8192 then begin
    Mutex.lock ticket_mutex;
    let key = ticket_key host port in
    (match Hashtbl.find_opt ticket_store key with
     | Some ts ->
         let ts = t :: ts in
         let rec cap n = function
           | [] -> []
           | x :: rest -> if n <= 0 then [] else x :: cap (n - 1) rest
         in
         Hashtbl.replace ticket_store key (cap 4 ts)
     | None ->
         if Hashtbl.length ticket_store >= 64 then begin
           (* evict one arbitrary host to stay bounded *)
           let victim = ref None in
           Hashtbl.iter
             (fun k _ -> if !victim = None then victim := Some k)
             ticket_store;
           (match !victim with
            | Some k -> Hashtbl.remove ticket_store k
            | None -> ())
         end;
         Hashtbl.replace ticket_store key [ t ]);
    Mutex.unlock ticket_mutex
  end

(* Pop the freshest unexpired ticket for [host:port], if any. *)
let take_ticket host port =
  if not (psk_enabled ()) then None
  else begin
    Mutex.lock ticket_mutex;
    let key = ticket_key host port in
    let now = Unix.gettimeofday () in
    let fresh t =
      now -. t.t_received < float_of_int t.t_lifetime
    in
    let result =
      match Hashtbl.find_opt ticket_store key with
      | None -> None
      | Some ts -> (
          match List.filter fresh ts with
          | [] ->
              Hashtbl.remove ticket_store key;
              None
          | t :: rest ->
              if rest = [] then Hashtbl.remove ticket_store key
              else Hashtbl.replace ticket_store key rest;
              Some t)
    in
    Mutex.unlock ticket_mutex;
    result
  end

let obfuscated_age t =
  let age_ms =
    int_of_float ((Unix.gettimeofday () -. t.t_received) *. 1000.0)
  in
  (age_ms + t.t_age_add) land 0xffffffff

(* Binder over the truncated ClientHello (RFC 8446 4.2.11.2):
   [prefix] is the HRR transcript prefix (message_hash(CH1) || HRR)
   or empty on the first hello. *)
let psk_binder t prefix truncated_ch =
  let cipher = t.t_cipher in
  let early = hkdf_extract cipher "" t.t_psk in
  let binder_key =
    derive_secret cipher early "res binder" (psk_hash cipher "")
  in
  let finished_key =
    Bear_tls_server.hkdf_expand_label ~cipher ~secret:binder_key
      ~label:"finished" ~context:"" ~len:(psk_hash_len cipher)
  in
  hmac cipher finished_key (psk_hash cipher (prefix ^ truncated_ch))

(* Handshake keys with a PSK in the early secret; same schedule as
   Bear_tls_server.derive_handshake_keys but Early Secret =
   HKDF-Extract(0, PSK) instead of zeros. *)
let derive_handshake_keys_psk ~cipher ~psk ~shared ~transcript_hash =
  let empty_hash = psk_hash cipher "" in
  let early = hkdf_extract cipher "" psk in
  let derived = derive_secret cipher early "derived" empty_hash in
  let handshake_secret = hkdf_extract cipher derived shared in
  let client_hs_secret =
    derive_secret cipher handshake_secret "c hs traffic"
      transcript_hash
  in
  let server_hs_secret =
    derive_secret cipher handshake_secret "s hs traffic"
      transcript_hash
  in
  let key_iv secret =
    ( Bear_tls_server.hkdf_expand_label ~cipher ~secret ~label:"key"
        ~context:""
        ~len:(match cipher with 0x1301 -> 16 | _ -> 32),
      Bear_tls_server.hkdf_expand_label ~cipher ~secret ~label:"iv"
        ~context:"" ~len:12 )
  in
  let client_hs_key, client_hs_iv = key_iv client_hs_secret in
  let server_hs_key, server_hs_iv = key_iv server_hs_secret in
  { Bear_tls_server.handshake_secret;
    client_hs_secret;
    server_hs_secret;
    client_hs_key;
    client_hs_iv;
    server_hs_key;
    server_hs_iv }

let master_secret_of ~cipher ~handshake_secret =
  let derived =
    derive_secret cipher handshake_secret "derived"
      (psk_hash cipher "")
  in
  hkdf_extract cipher derived
    (String.make (psk_hash_len cipher) '\x00')

(* Parse a NewSessionTicket handshake message and store it.
   [resumption_master] is Derive-Secret(Master, "res master",
   Transcript-Hash(CH..client Finished)) of this connection. *)
let handle_new_session_ticket ~host ~port ~cipher ~resumption_master
    msg =
  try
    let body = String.sub msg 4 (String.length msg - 4) in
    if String.length body < 13 then ()
    else begin
      let lifetime = min (get32 body 0) 604800 in
      let age_add = get32 body 4 in
      let nonce_len = Char.code body.[8] in
      let pos = 9 + nonce_len in
      if pos + 2 > String.length body then ()
      else begin
        let nonce = String.sub body 9 nonce_len in
        let ticket_len = get16 body pos in
        if pos + 2 + ticket_len > String.length body then ()
        else begin
          let identity = String.sub body (pos + 2) ticket_len in
          (* extensions (early_data max size etc.) are ignored:
             we never send early data *)
          let psk =
            Bear_tls_server.hkdf_expand_label ~cipher
              ~secret:resumption_master ~label:"resumption"
              ~context:nonce ~len:(psk_hash_len cipher)
          in
          if lifetime > 0 && identity <> "" then
            store_ticket host port
              { t_identity = identity;
                t_psk = psk;
                t_cipher = cipher;
                t_age_add = age_add;
                t_lifetime = lifetime;
                t_received = Unix.gettimeofday () }
        end
      end
    end
  with _ -> ()

(* ---------- ClientHello (Bun shape) ---------- *)

(* Returns (message, truncated, client_random) where [truncated]
   is the message
   without the PSK binders list, for binder computation; equal to
   the message when no PSK is offered. [psk] carries the ticket
   and the binder to embed (zero placeholder while computing). *)
let build_client_hello ~host ~shares ~psk ~session_id ~cookie =
  let is_ip =
    String.length host > 0
    && (let ok = ref true in
        String.iter
          (fun c ->
             if not ((c >= '0' && c <= '9') || c = '.' || c = ':') then
               ok := false)
          host;
        !ok)
  in
  let sni_ext =
    (* BoringSSL omits SNI for IP literals; extension order of the
       remaining extensions is unchanged. *)
    if is_ip then ""
    else ext 0 (vec16 (String.make 1 '\x00' ^ vec16 host))
  in
  let key_share =
    ext 51
      (vec16
         (String.concat ""
            (List.map
               (fun s -> u16 s.group ^ vec16 s.public)
               shares)))
  in
  let extensions =
    String.concat ""
      [ sni_ext;
        ext 23 "";
        ext 65281 "\x00";
        ext 10 (list16 bun_groups);
        ext 11 (vec8 "\x00");
        ext 35 "";
        ext 16 (vec16 (vec8 "http/1.1"));
        ext 5 "\x01\x00\x00\x00\x00";
        ext 13 (list16 bun_sigalgs);
        ext 18 "";
        key_share;
        ext 45 (vec8 "\x01");
        ext 43 (vec8 (u16 772 ^ u16 771));
        (* HelloRetryRequest cookie (RFC 8446 4.2.2): echoed
           verbatim (the vec16 payload from the HRR) in the
           second ClientHello; absent on the first, so the Bun
           hello shape is unchanged. pre_shared_key still goes
           last, after this. *)
        (match cookie with
         | None -> ""
         | Some data -> ext 44 data) ]
  in
  let client_random = random_bytes 32 in
  (* pre_shared_key MUST be the last extension (RFC 8446 4.2.11) *)
  let extensions, binders_len =
    match psk with
    | None -> (extensions, 0)
    | Some (t, binder) ->
        let identities =
          vec16 (vec16 t.t_identity ^ u32 (obfuscated_age t))
        in
        let binders = vec16 (vec8 binder) in
        ( extensions ^ ext 41 (identities ^ binders),
          String.length binders )
  in
  let body =
    u16 771 ^ client_random ^ vec8 session_id
    ^ list16 bun_ciphers ^ vec8 "\x00" ^ vec16 extensions
  in
  let msg = "\x01" ^ u24 (String.length body) ^ body in
  let truncated =
    String.sub msg 0 (String.length msg - binders_len)
  in
  (msg, truncated, client_random)

(* ---------- record layer ---------- *)

type conn = {
  read : Bytes.t -> int -> int -> int;
  write_all : string -> unit;
  close : unit -> unit;
  resumed : bool; (* PSK session resumption was accepted *)
  set_read_timeout : float -> unit;
}

type aead = { key : string; iv : string; mutable seq : int64 }

let nonce_of iv seq =
  let b = Bytes.of_string iv in
  for i = 0 to 7 do
    let idx = Bytes.length b - 1 - i in
    let byte =
      Int64.to_int (Int64.shift_right_logical seq (8 * i)) land 0xff
    in
    Bytes.set b idx
      (Char.chr (Char.code (Bytes.get b idx) lxor byte))
  done;
  Bytes.to_string b

type state = {
  (* Raw transport: a plain socket, a proxy CONNECT tunnel, or
     a TLS-to-proxy channel (https proxy) carrying this TLS
     session inside it. *)
  raw_read : Bytes.t -> int -> int -> int;
  raw_write_all : string -> unit;
  raw_close : unit -> unit;
  cipher : int;
  mutable send_aead : aead option;
  mutable recv_aead : aead option;
  mutable recv_plain : string; (* decrypted app data leftover *)
  mutable closed : bool;
  mutable server_app_secret : string;
  mutable client_app_secret : string;
  (* CCS + client Finished flight, held until the first
     application write so it coalesces with it in one write,
     like BoringSSL/Bun (measured 2026-12-17: Bun sends the
     ClientHello alone, then CCS+Finished+request together;
     sqrequest previously sent CCS right after ClientHello). *)
  mutable pending_flight : string;
  (* TLS 1.2 fallback: AEAD record layer differs (explicit GCM
     nonce / RFC 7905 ChaCha nonce, seq in AAD, no inner type)
     and encrypted records keep their real type (22 Finished,
     21 alert) instead of arriving as 23. *)
  mutable tls12 : bool;
  mutable recv_encrypted : bool;
}

let hash_len cipher = if cipher = 0x1302 then 48 else 32

let hash cipher s =
  if cipher = 0x1302 then Bear_tls_server.sha384 s
  else Bear_tls_server.sha256 s

let transcript_hash cipher msgs = hash cipher (String.concat "" msgs)

let write_raw st s = st.raw_write_all s

let read_exact_fd st n =
  let b = Bytes.create n in
  let rec go off =
    if off < n then begin
      let r = st.raw_read b off (n - off) in
      if r = 0 then fail "sqrequest: connection closed by peer";
      go (off + r)
    end
  in
  go 0;
  Bytes.to_string b

let record_bytes ?(version = 0x0303) typ payload =
  String.make 1 (Char.chr typ) ^ u16 version
  ^ u16 (String.length payload) ^ payload

(* ClientHello record carries legacy version 0x0301 in
   BoringSSL/Bun; everything after is 0x0303. *)
let send_client_hello st ch =
  write_raw st (record_bytes ~version:0x0301 22 ch)

let ccs_record = record_bytes 20 "\x01"

let seq_be seq =
  String.init 8 (fun i ->
      Char.chr
        (Int64.to_int (Int64.shift_right_logical seq (8 * (7 - i)))
         land 0xff))

(* TLS 1.2 AEAD suites in the Bun cipher list. ChaCha20-Poly1305
   (RFC 7905) has a 12-byte IV and no explicit nonce; AES-GCM
   (RFC 5288) has a 4-byte salt and an 8-byte explicit nonce. *)
let is_chacha12 cipher = cipher = 0xcca8 || cipher = 0xcca9

let encrypted_record st typ plaintext =
  match st.send_aead with
  | None -> fail "sqrequest: encrypt before keys"
  | Some a ->
      if st.tls12 then begin
        let seq = a.seq in
        a.seq <- Int64.succ a.seq;
        let aad =
          seq_be seq ^ String.make 1 (Char.chr typ) ^ u16 0x0303
          ^ u16 (String.length plaintext)
        in
        if is_chacha12 st.cipher then begin
          let nonce = nonce_of a.iv seq in
          let ct, tag =
            Bear_chacha.aead_encrypt ~key:a.key ~nonce ~aad plaintext
          in
          String.make 1 (Char.chr typ) ^ u16 0x0303
          ^ u16 (String.length ct + 16) ^ ct ^ tag
        end
        else begin
          (* explicit nonce = sequence number: unique per record
             under this key, as RFC 5288 requires *)
          let explicit = seq_be seq in
          let nonce = a.iv ^ explicit in
          let ct, tag =
            Bear_tls_server.aes_gcm_encrypt ~key:a.key ~nonce ~aad
              plaintext
          in
          String.make 1 (Char.chr typ) ^ u16 0x0303
          ^ u16 (8 + String.length ct + 16)
          ^ explicit ^ ct ^ tag
        end
      end
      else begin
        let inner = plaintext ^ String.make 1 (Char.chr typ) in
        let cipher_len = String.length inner + 16 in
        let header = "\x17" ^ u16 0x0303 ^ u16 cipher_len in
        let nonce = nonce_of a.iv a.seq in
        a.seq <- Int64.succ a.seq;
        let ct, tag =
          if st.cipher = 0x1303 then
            Bear_chacha.aead_encrypt ~key:a.key ~nonce ~aad:header inner
          else
            Bear_tls_server.aes_gcm_encrypt ~key:a.key ~nonce
              ~aad:header inner
        in
        header ^ ct ^ tag
      end

let encrypt_record st typ plaintext =
  write_raw st (encrypted_record st typ plaintext)

let decrypt_record12 st typ payload =
  match st.recv_aead with
  | None -> fail "sqrequest: encrypted record before keys"
  | Some a ->
      let seq = a.seq in
      a.seq <- Int64.succ a.seq;
      let explicit_len = if is_chacha12 st.cipher then 0 else 8 in
      if String.length payload < explicit_len + 16 then
        fail "sqrequest: short encrypted record";
      let plain_len =
        String.length payload - explicit_len - 16
      in
      let aad =
        seq_be seq ^ String.make 1 (Char.chr typ) ^ u16 0x0303
        ^ u16 plain_len
      in
      let nonce =
        if is_chacha12 st.cipher then nonce_of a.iv seq
        else a.iv ^ String.sub payload 0 8
      in
      let ct = String.sub payload explicit_len plain_len in
      let tag =
        String.sub payload (explicit_len + plain_len) 16
      in
      let plain =
        if is_chacha12 st.cipher then begin
          let pt, expected =
            Bear_chacha.aead_decrypt ~key:a.key ~nonce ~aad ct
          in
          if ct_equal expected tag then Some pt else None
        end
        else
          Bear_tls_server.aes_gcm_decrypt ~key:a.key ~nonce ~aad
            ~ciphertext:ct ~tag
      in
      (match plain with
       | None -> fail "sqrequest: record authentication failed"
       | Some pt -> (typ, pt))

let decrypt_record st header payload =
  match st.recv_aead with
  | None -> fail "sqrequest: encrypted record before keys"
  | Some a ->
      if String.length payload < 17 then
        fail "sqrequest: short encrypted record";
      let ct_len = String.length payload - 16 in
      let ct = String.sub payload 0 ct_len in
      let tag = String.sub payload ct_len 16 in
      let nonce = nonce_of a.iv a.seq in
      a.seq <- Int64.succ a.seq;
      let plain =
        if st.cipher = 0x1303 then begin
          let pt, expected =
            Bear_chacha.aead_decrypt ~key:a.key ~nonce ~aad:header ct
          in
          if ct_equal expected tag then Some pt else None
        end
        else
          Bear_tls_server.aes_gcm_decrypt ~key:a.key ~nonce ~aad:header
            ~ciphertext:ct ~tag
      in
      (match plain with
       | None -> fail "sqrequest: record authentication failed"
       | Some pt ->
           (* strip zero padding, last nonzero byte is inner type *)
           let i = ref (String.length pt - 1) in
           while !i >= 0 && pt.[!i] = '\x00' do
             decr i
           done;
           if !i < 0 then fail "sqrequest: empty inner plaintext";
           (Char.code pt.[!i], String.sub pt 0 !i))

(* Read one record; returns (type, payload), decrypting app-data
   records when keys are installed. CCS is returned as type 20. *)
let read_record st =
  let header = read_exact_fd st 5 in
  let typ = Char.code header.[0] in
  let len = get16 header 3 in
  if len > 18432 then fail "sqrequest: oversized TLS record";
  let payload = read_exact_fd st len in
  if st.tls12 && st.recv_encrypted && typ <> 20 then
    decrypt_record12 st typ payload
  else if typ = 23 && st.recv_aead <> None then
    decrypt_record st header payload
  else (typ, payload)

let alert_name desc =
  match desc with
  | 0 -> "close_notify"
  | 10 -> "unexpected_message"
  | 20 -> "bad_record_mac"
  | 40 -> "handshake_failure"
  | 42 -> "bad_certificate"
  | 43 -> "unsupported_certificate"
  | 44 -> "certificate_revoked"
  | 45 -> "certificate_expired"
  | 46 -> "certificate_unknown"
  | 47 -> "illegal_parameter"
  | 48 -> "unknown_ca"
  | 49 -> "access_denied"
  | 50 -> "decode_error"
  | 51 -> "decrypt_error"
  | 70 -> "protocol_version"
  | 71 -> "insufficient_security"
  | 80 -> "internal_error"
  | 86 -> "inappropriate_fallback"
  | 90 -> "user_canceled"
  | 109 -> "missing_extension"
  | 110 -> "unsupported_extension"
  | 112 -> "unrecognized_name"
  | 113 -> "bad_certificate_status_response"
  | 115 -> "bad_certificate_hash_value"
  | 116 -> "certificate_required"
  | 120 -> "no_application_protocol"
  | n -> Printf.sprintf "alert_%d" n

(* ---------- handshake parsing ---------- *)

let split_handshake buf =
  let rec go acc pos =
    if pos + 4 > String.length buf then
      (List.rev acc, String.sub buf pos (String.length buf - pos))
    else begin
      let len = get24 buf (pos + 1) in
      if pos + 4 + len > String.length buf then
        (List.rev acc, String.sub buf pos (String.length buf - pos))
      else
        go (String.sub buf pos (4 + len) :: acc) (pos + 4 + len)
    end
  in
  go [] 0

type server_hello = {
  sh_cipher : int;
  sh_group : int;
  sh_share : string;
  sh_is_hrr : bool;
  sh_cookie : string option;
  (* 772 when supported_versions negotiated TLS 1.3, else the
     legacy version (771 = TLS 1.2 fallback) *)
  sh_version : int;
  sh_random : string;
  sh_extensions : (int * string) list;
  sh_psk_index : int option;
  sh_session_id : string;
}

let hrr_random =
  "\xCF\x21\xAD\x74\xE5\x9A\x61\x11\xBE\x1D\x8C\x02\x1E\x65\xB8\x91\
   \xC2\xA2\x11\x16\x7A\xBB\x8C\x5E\x07\x9E\x09\xE2\xC8\xA8\x33\x9C"

let parse_server_hello msg =
  if String.length msg < 4 || msg.[0] <> '\x02' then
    fail "sqrequest: expected ServerHello";
  let body = String.sub msg 4 (String.length msg - 4) in
  if String.length body < 38 then fail "sqrequest: short ServerHello";
  let random = String.sub body 2 32 in
  let pos = ref 34 in
  let sid_len = Char.code body.[!pos] in
  if !pos + 1 + sid_len > String.length body then
    fail "sqrequest: short ServerHello";
  let session_id = String.sub body (!pos + 1) sid_len in
  pos := !pos + 1 + sid_len;
  if !pos + 3 > String.length body then
    fail "sqrequest: short ServerHello";
  let cipher = get16 body !pos in
  pos := !pos + 2;
  if body.[!pos] <> '\x00' then
    fail "sqrequest: server chose TLS compression";
  incr pos (* compression *);
  let ext_len =
    if !pos + 2 <= String.length body then get16 body !pos else 0
  in
  pos := !pos + 2;
  let stop = min (String.length body) (!pos + ext_len) in
  let group = ref 0 and share = ref "" and cookie = ref None in
  let negotiated = ref None in
  let extensions = ref [] in
  let psk_index = ref None in
  while !pos + 4 <= stop do
    let ty = get16 body !pos in
    let len = get16 body (!pos + 2) in
    if !pos + 4 + len > stop then
      fail "sqrequest: truncated ServerHello extension";
    let data = String.sub body (!pos + 4) len in
    extensions := (ty, data) :: !extensions;
    (match ty with
     | 43 ->
         if len = 2 then negotiated := Some (get16 data 0)
         else fail "sqrequest: bad supported_versions in ServerHello"
     | 51 ->
         (* ServerHello: group + vec16 share. HelloRetryRequest:
            group only (2 bytes), no share. *)
         if len = 2 then group := get16 data 0
         else if len >= 4 then begin
           group := get16 data 0;
           let slen = get16 data 2 in
           share := String.sub data 4 (min slen (len - 4))
         end
     | 44 -> cookie := Some data
     | 41 -> if len = 2 then psk_index := Some (get16 data 0)
     | _ -> ());
    pos := !pos + 4 + len
  done;
  let legacy_version = get16 body 0 in
  let version =
    match !negotiated with
    | Some 772 ->
        if not (List.mem cipher [ 0x1301; 0x1302; 0x1303 ]) then
          fail "sqrequest: TLS 1.3 with non-TLS1.3 cipher 0x%04x"
            cipher;
        772
    | Some v ->
        fail "sqrequest: server negotiated unsupported TLS version %d" v
    | None ->
        (* No supported_versions: TLS 1.2 (or older) fallback. *)
        if legacy_version <> 771 then
          fail
            "sqrequest: server negotiated legacy TLS version 0x%04x \
             (only TLS 1.2 fallback is supported)"
            legacy_version;
        if List.mem cipher [ 0x1301; 0x1302; 0x1303 ] then
          fail "sqrequest: TLS 1.2 with TLS1.3 cipher 0x%04x" cipher;
        if not (List.mem cipher bun_ciphers) then
          fail "sqrequest: server chose cipher 0x%04x we did not offer"
            cipher;
        (* RFC 8446 downgrade sentinel: a 1.3-capable server that
           negotiates 1.2 stamps the random; abort if seen, since
           we offered 1.3. *)
        let suffix =
          String.sub random 24 8
        in
        if suffix = "DOWNGRD\x01" || suffix = "DOWNGRD\x00" then
          fail
            "sqrequest: TLS downgrade sentinel in ServerHello \
             (possible downgrade attack)";
        771
  in
  if version = 771 && !psk_index <> None then
    fail "sqrequest: pre_shared_key selected in TLS 1.2 ServerHello";
  {
    sh_cipher = cipher;
    sh_group = !group;
    sh_share = !share;
    sh_is_hrr = ct_equal random hrr_random;
    sh_cookie = !cookie;
    sh_version = version;
    sh_random = random;
    sh_extensions = List.rev !extensions;
    sh_psk_index = !psk_index;
    sh_session_id = session_id;
  }

let parse_extensions body pos =
  (* body[pos..] = vec16 extensions; returns (type,data) list *)
  if pos + 2 > String.length body then []
  else begin
    let total = get16 body pos in
    let stop = min (String.length body) (pos + 2 + total) in
    let p = ref (pos + 2) in
    let acc = ref [] in
    while !p + 4 <= stop do
      let ty = get16 body !p in
      let len = get16 body (!p + 2) in
      acc := (ty, String.sub body (!p + 4) len) :: !acc;
      p := !p + 4 + len
    done;
    List.rev !acc
  end

let parse_certificate msg =
  (* returns DER list, leaf first *)
  let body = String.sub msg 4 (String.length msg - 4) in
  if String.length body < 4 then fail "sqrequest: short Certificate";
  let ctx_len = Char.code body.[0] in
  let pos = ref (1 + ctx_len) in
  let list_len = get24 body !pos in
  pos := !pos + 3;
  let stop = min (String.length body) (!pos + list_len) in
  let ders = ref [] in
  while !pos + 3 <= stop do
    let cert_len = get24 body !pos in
    pos := !pos + 3;
    if !pos + cert_len > String.length body then
      fail "sqrequest: truncated certificate";
    ders := String.sub body !pos cert_len :: !ders;
    pos := !pos + cert_len;
    (* per-entry extensions vec16 *)
    if !pos + 2 <= String.length body then begin
      let elen = get16 body !pos in
      pos := !pos + 2 + elen
    end
  done;
  List.rev !ders

let ca_anchors_pem () =
  let read_file path =
    try
      let ic = open_in_bin path in
      let len = in_channel_length ic in
      let s = really_input_string ic len in
      close_in ic;
      Some s
    with _ -> None
  in
  match Sys.getenv_opt "SQREQUEST_CA_FILE" with
  | Some path -> (
      match read_file path with
      | Some pem -> Some pem
      | None ->
          fail "sqrequest: SQREQUEST_CA_FILE %s unreadable" path)
  | None -> (
      match Sys.getenv_opt "SSL_CERT_FILE" with
      | Some path -> read_file path
      | None -> None)

(* ---------- TLS 1.2 fallback (ECDHE + AEAD only) ----------
   The Bun ClientHello already offers the TLS 1.2 suites and
   groups; when a server does not negotiate 1.3 (no
   supported_versions in ServerHello) we complete a 1.2 handshake
   instead of failing. Only the ECDHE+AEAD suites are implemented:
   ECDHE-RSA/ECDSA with AES-128/256-GCM or ChaCha20-Poly1305,
   groups X25519/P-256/P-384. CBC and static-RSA suites in the
   offered list are rejected with an explicit error. Certificate
   chain + hostname verification is the same strict path as 1.3;
   ServerKeyExchange signature is verified against the leaf.
   Extended master secret is honoured when the server echoes it. *)

type suite12 = {
  s12_key_len : int;
  s12_iv_len : int;
  s12_sha384 : bool;
  s12_ecdsa_auth : bool;
}

let suite12_of_cipher = function
  | 0xc02b ->
      Some
        { s12_key_len = 16; s12_iv_len = 4; s12_sha384 = false;
          s12_ecdsa_auth = true }
  | 0xc02f ->
      Some
        { s12_key_len = 16; s12_iv_len = 4; s12_sha384 = false;
          s12_ecdsa_auth = false }
  | 0xc02c ->
      Some
        { s12_key_len = 32; s12_iv_len = 4; s12_sha384 = true;
          s12_ecdsa_auth = true }
  | 0xc030 ->
      Some
        { s12_key_len = 32; s12_iv_len = 4; s12_sha384 = true;
          s12_ecdsa_auth = false }
  | 0xcca9 ->
      Some
        { s12_key_len = 32; s12_iv_len = 12; s12_sha384 = false;
          s12_ecdsa_auth = true }
  | 0xcca8 ->
      Some
        { s12_key_len = 32; s12_iv_len = 12; s12_sha384 = false;
          s12_ecdsa_auth = false }
  | _ -> None

let hash12 suite s =
  if suite.s12_sha384 then Bear_tls_server.sha384 s
  else Bear_tls_server.sha256 s

let hmac12 suite key msg =
  let block = if suite.s12_sha384 then 128 else 64 in
  let key =
    if String.length key > block then hash12 suite key else key
  in
  let key =
    key ^ String.make (block - String.length key) '\x00'
  in
  let xor_with byte =
    String.map (fun c -> Char.chr (Char.code c lxor byte)) key
  in
  hash12 suite
    (xor_with 0x5c ^ hash12 suite (xor_with 0x36 ^ msg))

(* TLS 1.2 PRF (RFC 5246 5): P_hash with the suite hash. *)
let prf12 suite secret label seed len =
  let seed = label ^ seed in
  let rec go a acc have =
    if have >= len then String.sub (String.concat "" (List.rev acc)) 0 len
    else
      let a = hmac12 suite secret a in
      let out = hmac12 suite secret (a ^ seed) in
      go a (out :: acc) (have + String.length out)
  in
  go seed [] 0

let parse_certificate12 msg =
  (* TLS 1.2 Certificate: vec24 of vec24 DER, leaf first *)
  let body = String.sub msg 4 (String.length msg - 4) in
  if String.length body < 3 then fail "sqrequest: short Certificate";
  let list_len = get24 body 0 in
  let stop = min (String.length body) (3 + list_len) in
  let pos = ref 3 in
  let ders = ref [] in
  while !pos + 3 <= stop do
    let cert_len = get24 body !pos in
    pos := !pos + 3;
    if !pos + cert_len > String.length body then
      fail "sqrequest: truncated certificate";
    ders := String.sub body !pos cert_len :: !ders;
    pos := !pos + cert_len
  done;
  List.rev !ders

let handshake_tls12 st ~host ~sh ~client_random ~transcript =
  let suite =
    match suite12_of_cipher sh.sh_cipher with
    | Some suite -> suite
    | None ->
        fail
          "sqrequest: server chose TLS 1.2 cipher 0x%04x; only \
           ECDHE+AEAD suites are supported (no CBC, no static RSA)"
          sh.sh_cipher
  in
  st.tls12 <- true;
  let add_transcript msg = transcript := !transcript @ [ msg ] in
  let transcript_hash12 () =
    hash12 suite (String.concat "" !transcript)
  in
  (* ServerHello extensions we care about. *)
  let extended_master_secret = ref false in
  List.iter
    (fun (ty, data) ->
       match ty with
       | 23 -> extended_master_secret := true
       | 16 ->
           if
             String.length data < 3
             || String.sub data 3 (Char.code data.[2]) <> "http/1.1"
           then fail "sqrequest: server ALPN is not http/1.1"
       | 65281 ->
           if data <> "\x00" then
             fail "sqrequest: bad renegotiation_info in ServerHello"
       | _ -> ())
    sh.sh_extensions;
  (* Buffered handshake-message reader over plaintext records. *)
  let hs_buf = ref "" in
  let hs_queue = ref [] in
  let alert_fail payload =
    if String.length payload >= 2 then
      fail "sqrequest: TLS alert from server: %s"
        (alert_name (Char.code payload.[1]))
    else fail "sqrequest: TLS alert from server"
  in
  let rec next_msg () =
    match !hs_queue with
    | msg :: rest ->
        hs_queue := rest;
        msg
    | [] -> (
        let typ, payload = read_record st in
        match typ with
        | 22 ->
            let msgs, leftover = split_handshake (!hs_buf ^ payload) in
            hs_buf := leftover;
            hs_queue := msgs;
            next_msg ()
        | 21 -> alert_fail payload
        | 20 -> fail "sqrequest: unexpected ChangeCipherSpec"
        | _ -> fail "sqrequest: unexpected record type %d" typ)
  in
  (* Server flight: Certificate, ServerKeyExchange,
     [CertificateRequest], ServerHelloDone. *)
  let cert_ders = ref [] in
  let ske = ref None in
  let cert_requested = ref false in
  let server_hello_done = ref false in
  while not !server_hello_done do
    let msg = next_msg () in
    if String.length msg < 4 then
      fail "sqrequest: short handshake message";
    match Char.code msg.[0] with
    | 11 ->
        cert_ders := parse_certificate12 msg;
        add_transcript msg
    | 12 ->
        ske := Some msg;
        add_transcript msg
    | 13 ->
        cert_requested := true;
        add_transcript msg
    | 22 ->
        (* CertificateStatus (OCSP stapling): accepted, not
           verified, same posture as TLS 1.3 status_request *)
        add_transcript msg
    | 14 ->
        add_transcript msg;
        server_hello_done := true
    | other ->
        fail "sqrequest: unexpected TLS 1.2 handshake type %d" other
  done;
  let leaf =
    match !cert_ders with
    | [] -> fail "sqrequest: server sent no certificate"
    | leaf :: _ -> leaf
  in
  (* Certificate chain + hostname, strict (same as TLS 1.3). *)
  (match
     Bear_tls_server.verify_server_chain
       ~anchors_pem:(ca_anchors_pem ()) ~host !cert_ders
   with
   | Ok () -> ()
   | Error e -> raise (Tls_error e));
  (* ServerKeyExchange: named-curve ECDHE params + signature over
     client_random || server_random || params. *)
  let ske_msg =
    match !ske with
    | Some msg -> msg
    | None ->
        fail "sqrequest: ECDHE suite without ServerKeyExchange"
  in
  let ske_body = String.sub ske_msg 4 (String.length ske_msg - 4) in
  if String.length ske_body < 4 || ske_body.[0] <> '\x03' then
    fail "sqrequest: unsupported ServerKeyExchange curve type";
  let group = get16 ske_body 1 in
  if not (List.mem group [ 29; 23; 24 ]) then
    fail
      "sqrequest: server chose TLS 1.2 group %d; only \
       X25519/P-256/P-384 are supported"
      group;
  let pub_len = Char.code ske_body.[3] in
  if String.length ske_body < 4 + pub_len + 4 then
    fail "sqrequest: short ServerKeyExchange";
  let server_public = String.sub ske_body 4 pub_len in
  let params = String.sub ske_body 0 (4 + pub_len) in
  let sigalg = get16 ske_body (4 + pub_len) in
  let sig_len = get16 ske_body (6 + pub_len) in
  if String.length ske_body < 8 + pub_len + sig_len then
    fail "sqrequest: short ServerKeyExchange signature";
  let signature = String.sub ske_body (8 + pub_len) sig_len in
  if sigalg = 0x0201 then
    fail
      "sqrequest: server signed ServerKeyExchange with \
       rsa_pkcs1_sha1, which is not supported";
  if not (List.mem sigalg bun_sigalgs) then
    fail
      "sqrequest: server signed ServerKeyExchange with sigalg \
       0x%04x we did not offer"
      sigalg;
  let rsa_sigalg =
    List.mem sigalg [ 0x0401; 0x0501; 0x0601; 0x0804; 0x0805; 0x0806 ]
  in
  if suite.s12_ecdsa_auth = rsa_sigalg then
    fail
      "sqrequest: ServerKeyExchange sigalg 0x%04x does not match \
       cipher 0x%04x authentication"
      sigalg sh.sh_cipher;
  if
    not
      (Bear_tls_server.verify_tls12_signature ~leaf_der:leaf ~sigalg
         ~msg:(client_random ^ sh.sh_random ^ params) ~signature)
  then fail "sqrequest: ServerKeyExchange signature invalid";
  (* ClientKeyExchange with a fresh ephemeral for the group. *)
  let share = make_share group in
  let shared = share.agree server_public in
  let pre_master =
    if group = 29 then shared
    else begin
      (* RFC 4492 5.10: EC premaster is the x-coordinate with
         leading zero bytes stripped *)
      let i = ref 0 in
      while !i < String.length shared - 1 && shared.[!i] = '\x00' do
        incr i
      done;
      String.sub shared !i (String.length shared - !i)
    end
  in
  let flight = Buffer.create 256 in
  if !cert_requested then begin
    (* empty Certificate: we have no client cert *)
    let cert_msg = "\x0b\x00\x00\x03\x00\x00\x00" in
    Buffer.add_string flight (record_bytes 22 cert_msg);
    add_transcript cert_msg
  end;
  let cke_body = vec8 share.public in
  let cke_msg = "\x10" ^ u24 (String.length cke_body) ^ cke_body in
  Buffer.add_string flight (record_bytes 22 cke_msg);
  add_transcript cke_msg;
  (* Master secret: extended (RFC 7627) when echoed, else classic. *)
  let master_secret =
    if !extended_master_secret then
      prf12 suite pre_master "extended master secret"
        (transcript_hash12 ()) 48
    else
      prf12 suite pre_master "master secret"
        (client_random ^ sh.sh_random) 48
  in
  let key_block =
    prf12 suite master_secret "key expansion"
      (sh.sh_random ^ client_random)
      (2 * (suite.s12_key_len + suite.s12_iv_len))
  in
  let client_key = String.sub key_block 0 suite.s12_key_len in
  let server_key =
    String.sub key_block suite.s12_key_len suite.s12_key_len
  in
  let client_iv =
    String.sub key_block (2 * suite.s12_key_len) suite.s12_iv_len
  in
  let server_iv =
    String.sub key_block
      ((2 * suite.s12_key_len) + suite.s12_iv_len)
      suite.s12_iv_len
  in
  (* CCS + Finished under the new keys (seq 0, then app data
     continues the sequence). Unlike TLS 1.3 this flight cannot
     wait for the first write: the server Finished depends on it. *)
  Buffer.add_string flight ccs_record;
  st.send_aead <- Some { key = client_key; iv = client_iv; seq = 0L };
  let client_verify =
    prf12 suite master_secret "client finished" (transcript_hash12 ())
      12
  in
  let client_finished = "\x14" ^ u24 12 ^ client_verify in
  Buffer.add_string flight (encrypted_record st 22 client_finished);
  add_transcript client_finished;
  write_raw st (Buffer.contents flight);
  (* Server flight 2: [NewSessionTicket] CCS Finished. The ticket
     is ignored (no resumption yet). *)
  let server_finished = ref false in
  while not !server_finished do
    match !hs_queue with
    | msg :: rest ->
        hs_queue := rest;
        (match Char.code msg.[0] with
         | 4 ->
             (* NewSessionTicket: ignored (no resumption yet) but
                part of the Finished transcript as sent *)
             add_transcript msg
         | 20 ->
             if not st.recv_encrypted then
               fail "sqrequest: server Finished before ChangeCipherSpec";
             let expected =
               prf12 suite master_secret "server finished"
                 (transcript_hash12 ()) 12
             in
             let body = String.sub msg 4 (String.length msg - 4) in
             if not (ct_equal body expected) then
               fail "sqrequest: server Finished verify failed";
             server_finished := true
         | other ->
             fail "sqrequest: unexpected TLS 1.2 handshake type %d"
               other)
    | [] -> (
        let typ, payload = read_record st in
        match typ with
        | 20 ->
            if st.recv_encrypted then
              fail "sqrequest: duplicate ChangeCipherSpec";
            if payload <> "\x01" then
              fail "sqrequest: bad ChangeCipherSpec";
            st.recv_aead <-
              Some { key = server_key; iv = server_iv; seq = 0L };
            st.recv_encrypted <- true
        | 22 ->
            let msgs, leftover = split_handshake (!hs_buf ^ payload) in
            hs_buf := leftover;
            hs_queue := msgs
        | 21 -> alert_fail payload
        | _ -> fail "sqrequest: unexpected record type %d" typ)
  done

(* Application-data conn over an established state (either
   version). TLS 1.3 post-handshake KeyUpdate/NewSessionTicket are
   handled here; TLS 1.2 post-handshake messages (ticket,
   HelloRequest renegotiation) are ignored. *)
let conn_of_state ?(resumed = false) ?(on_ticket = fun _ -> ()) st =
  let update_keys secret =
    let next =
      Bear_tls_server.hkdf_expand_label ~cipher:st.cipher ~secret
        ~label:"traffic upd" ~context:"" ~len:(hash_len st.cipher)
    in
    let key_len = match st.cipher with 0x1301 -> 16 | _ -> 32 in
    let key =
      Bear_tls_server.hkdf_expand_label ~cipher:st.cipher ~secret:next
        ~label:"key" ~context:"" ~len:key_len
    in
    let iv =
      Bear_tls_server.hkdf_expand_label ~cipher:st.cipher ~secret:next
        ~label:"iv" ~context:"" ~len:12
    in
    (next, { key; iv; seq = 0L })
  in
  let flush_flight () =
    if st.pending_flight <> "" then begin
      let flight = st.pending_flight in
      st.pending_flight <- "";
      write_raw st flight
    end
  in
  let rec read_app buf off len =
    if st.pending_flight <> "" then flush_flight ();
    if st.recv_plain <> "" then begin
      let n = min len (String.length st.recv_plain) in
      Bytes.blit_string st.recv_plain 0 buf off n;
      st.recv_plain <-
        String.sub st.recv_plain n (String.length st.recv_plain - n);
      n
    end
    else if st.closed then 0
    else begin
      (* Abrupt TCP close without close_notify is EOF at the
         application layer (close-delimited HTTP bodies rely on
         it; truncation is judged by HTTP framing above). *)
      let typ, payload =
        try read_record st
        with Tls_error _ ->
          st.closed <- true;
          (21, "")
      in
      match typ with
      | 23 ->
          st.recv_plain <- payload;
          read_app buf off len
      | 20 -> read_app buf off len
      | 21 ->
          st.closed <- true;
          0
      | 22 ->
          (* post-handshake: NewSessionTicket (stored for PSK
             resumption via on_ticket; no-op on TLS 1.2),
             KeyUpdate (1.3 only; rotate + ack if asked) *)
          let msgs, _ = split_handshake payload in
          List.iter
            (fun msg ->
               match Char.code msg.[0] with
               | 4 -> on_ticket msg (* NewSessionTicket *)
               | 24 when not st.tls12 ->
                   let next, aead = update_keys st.server_app_secret in
                   st.server_app_secret <- next;
                   st.recv_aead <- Some aead;
                   if String.length msg >= 5 && msg.[4] = '\x01' then begin
                     encrypt_record st 22 "\x18\x00\x00\x01\x00";
                     let next, aead = update_keys st.client_app_secret in
                     st.client_app_secret <- next;
                     st.send_aead <- Some aead
                   end
               | _ -> ())
            msgs;
          read_app buf off len
      | _ -> fail "sqrequest: unexpected record type %d" typ
    end
  in
  {
    resumed;
    set_read_timeout = (fun _ -> ());
    read = read_app;
    write_all =
      (fun s ->
         (* One write for the whole flight: pending CCS+Finished
            plus every application record, like BoringSSL's
            buffered BIO (record fragmentation at 16384 is
            unchanged; only TCP write coalescing matches). *)
         let buf = Buffer.create (String.length s + 1024) in
         if st.pending_flight <> "" then begin
           Buffer.add_string buf st.pending_flight;
           st.pending_flight <- ""
         end;
         let rec go off =
           if off < String.length s then begin
             let n = min 16384 (String.length s - off) in
             Buffer.add_string buf
               (encrypted_record st 23 (String.sub s off n));
             go (off + n)
           end
         in
         go 0;
         if Buffer.length buf > 0 then
           write_raw st (Buffer.contents buf));
    close =
      (fun () ->
         if not st.closed then begin
           st.closed <- true;
           (* Bun/BoringSSL fetch closes with a plain FIN, no
              close_notify record (measured). Match it. *)
           try st.raw_close () with _ -> ()
         end);
  }

(* ---------- connect ---------- *)

(* TLS over an already-connected raw transport: a direct socket
   ([connect] below), a proxy CONNECT tunnel, or a TLS channel
   to an https proxy. [host]/[port] are the origin's, for SNI,
   certificate verification and the PSK ticket store. On error
   the raw transport is closed. *)
let connect_over ~host ~port ~raw_read ~raw_write_all ~raw_close =
  try
    let st =
      {
        raw_read;
        raw_write_all;
        raw_close;
        cipher = 0x1301;
        send_aead = None;
        recv_aead = None;
        recv_plain = "";
        closed = false;
        server_app_secret = "";
        client_app_secret = "";
        pending_flight = "";
        tls12 = false;
        recv_encrypted = false;
      }
    in
    let transcript = ref [] in
    let add_transcript msg = transcript := !transcript @ [ msg ] in
    (* Offer a stored ticket for this host, if any (single-use).
       First connection to a host offers none: hello shape is the
       measured Bun shape, unchanged. *)
    let offered = take_ticket host port in
    (* legacy_session_id is fixed for the connection: the second
       ClientHello after a HelloRetryRequest MUST reuse it
       (RFC 8446 4.1.2), and the HRR echoes it back. *)
    let session_id = random_bytes 32 in
    let build_ch shares binder_prefix cookie =
      match offered with
      | None ->
          let msg, _truncated, client_random =
            build_client_hello ~host ~shares ~psk:None ~session_id
              ~cookie
          in
          (msg, client_random)
      | Some t ->
          let placeholder =
            String.make (psk_hash_len t.t_cipher) '\x00'
          in
          let msg, truncated, client_random =
            build_client_hello ~host ~shares
              ~psk:(Some (t, placeholder)) ~session_id ~cookie
          in
          let binder = psk_binder t binder_prefix truncated in
          (* binder is the last field of the message *)
          ( String.sub msg 0
              (String.length msg - String.length binder)
            ^ binder,
            client_random )
    in
    (* ClientHello with MLKEM + X25519 shares (Bun shape). *)
    let shares = [ make_mlkem_share (); make_x25519_share () ] in
    let ch, client_random = build_ch shares "" None in
    add_transcript ch;
    send_client_hello st ch;
    (* ServerHello, with one HelloRetryRequest round if demanded. *)
    let rec read_server_hello shares retried =
      let typ, payload = read_record st in
      match typ with
      | 20 -> read_server_hello shares retried
      | 21 ->
          if String.length payload >= 2 then
            fail "sqrequest: TLS alert from server: %s"
              (alert_name (Char.code payload.[1]))
          else fail "sqrequest: TLS alert from server"
      | 22 -> (
          let msgs, _ = split_handshake payload in
          match msgs with
          | [] -> read_server_hello shares retried
          | msg :: _ ->
              let sh = parse_server_hello msg in
              if sh.sh_is_hrr then begin
                (* A second HelloRetryRequest MUST abort the
                   handshake (RFC 8446 4.1.4). *)
                if retried then
                  fail
                    "sqrequest: second HelloRetryRequest                      (unexpected_message)";
                if sh.sh_version <> 772 then
                  fail
                    "sqrequest: HelloRetryRequest without                      TLS 1.3 supported_versions";
                if sh.sh_session_id <> session_id then
                  fail
                    "sqrequest: HelloRetryRequest session id                      echo mismatch";
                (* Cookie extension payload is cookie<1..2^16-1>
                   (vec16); echo it verbatim in CH2. Servers
                   that send one (stateless HRR) reject a CH2
                   without it. *)
                (match sh.sh_cookie with
                 | None -> ()
                 | Some data ->
                     if
                       String.length data < 3
                       || get16 data 0 <> String.length data - 2
                     then
                       fail
                         "sqrequest: malformed HelloRetryRequest                           cookie");
                (* transcript becomes message_hash(CH) || HRR || CH2 *)
                let cipher = sh.sh_cipher in
                let ch_hash = transcript_hash cipher !transcript in
                let message_hash =
                  "\xFE" ^ u24 (hash_len cipher) ^ ch_hash
                in
                transcript := [ message_hash; msg ];
                let share = make_share sh.sh_group in
                (* binder transcript includes the HRR prefix *)
                let ch2, _client_random2 =
                  build_ch [ share ] (message_hash ^ msg)
                    sh.sh_cookie
                in
                add_transcript ch2;
                send_client_hello st ch2;
                read_server_hello [ share ] true
              end
              else (sh, msg, shares))
      | _ -> fail "sqrequest: unexpected record type %d" typ
    in
    let sh, sh_msg, shares = read_server_hello shares false in
    let st = { st with cipher = sh.sh_cipher } in
    add_transcript sh_msg;
    if sh.sh_version = 771 then begin
      handshake_tls12 st ~host ~sh ~client_random ~transcript;
      Ok (conn_of_state st)
    end
    else begin
    let share =
      match List.find_opt (fun s -> s.group = sh.sh_group) shares with
      | Some s -> s
      | None ->
          fail "sqrequest: server chose group %d we did not share"
            sh.sh_group
    in
    let shared = share.agree sh.sh_share in
    let resumed =
      match sh.sh_psk_index, offered with
      | Some 0, Some t ->
          if t.t_cipher <> st.cipher then
            fail
              "sqrequest: server selected PSK with mismatched                cipher hash";
          true
      | Some _, _ ->
          fail "sqrequest: server selected PSK we did not offer"
      | None, _ -> false
    in
    let hs_keys =
      let th = transcript_hash st.cipher !transcript in
      match resumed, offered with
      | true, Some t ->
          derive_handshake_keys_psk ~cipher:st.cipher ~psk:t.t_psk
            ~shared ~transcript_hash:th
      | _ ->
          Bear_tls_server.derive_handshake_keys ~cipher:st.cipher
            ~shared ~transcript_hash:th
    in
    st.recv_aead <-
      Some
        { key = hs_keys.server_hs_key; iv = hs_keys.server_hs_iv; seq = 0L };
    st.send_aead <-
      Some
        { key = hs_keys.client_hs_key; iv = hs_keys.client_hs_iv; seq = 0L };
    (* Encrypted flight: EE, [CertReq], Cert, CertVerify, Finished. *)
    let cert_ders = ref [] in
    let cert_requested = ref false in
    let cert_context = ref "" in
    let server_finished = ref false in
    let hs_buf = ref "" in
    let pending_tickets = ref [] in
    let transcript_before_cv = ref "" in
    while not !server_finished do
      let typ, payload = read_record st in
      match typ with
      | 20 -> ()
      | 21 ->
          if String.length payload >= 2 then
            fail "sqrequest: TLS alert from server: %s"
              (alert_name (Char.code payload.[1]))
          else fail "sqrequest: TLS alert from server"
      | 22 ->
          hs_buf := !hs_buf ^ payload;
          let msgs, leftover = split_handshake !hs_buf in
          hs_buf := leftover;
          List.iter
            (fun msg ->
               if String.length msg < 4 then
                 fail "sqrequest: short handshake message";
               match Char.code msg.[0] with
               | 4 ->
                   (* NewSessionTicket coalesced with the server
                      flight; stored once the resumption master
                      secret exists (after client Finished). Not
                      part of the transcript. *)
                   pending_tickets := msg :: !pending_tickets
               | 8 ->
                   (* EncryptedExtensions *)
                   let body =
                     String.sub msg 4 (String.length msg - 4)
                   in
                   List.iter
                     (fun (ty, data) ->
                        if ty = 16 then begin
                          (* ALPN: vec16 of vec8 *)
                          if
                            String.length data < 3
                            || String.sub data 3
                                 (Char.code data.[2])
                               <> "http/1.1"
                          then
                            fail
                              "sqrequest: server ALPN is not http/1.1"
                        end)
                     (parse_extensions body 0);
                   add_transcript msg
               | 13 ->
                   (* CertificateRequest: no client cert; answer
                      with empty Certificate after server Finished. *)
                   cert_requested := true;
                   let body =
                     String.sub msg 4 (String.length msg - 4)
                   in
                   if String.length body >= 1 then
                     cert_context :=
                       String.sub body 1 (Char.code body.[0]);
                   add_transcript msg
               | 11 ->
                   cert_ders := parse_certificate msg;
                   add_transcript msg
               | 15 ->
                   (* CertificateVerify: transcript is CH..Cert *)
                   transcript_before_cv :=
                     transcript_hash st.cipher !transcript;
                   let body =
                     String.sub msg 4 (String.length msg - 4)
                   in
                   if String.length body < 4 then
                     fail "sqrequest: short CertificateVerify";
                   let sigalg = get16 body 0 in
                   let sig_len = get16 body 2 in
                   let signature = String.sub body 4 sig_len in
                   (match !cert_ders with
                    | [] ->
                        fail
                          "sqrequest: CertificateVerify without \
                           certificate"
                    | leaf :: _ ->
                        if
                          not
                            (Bear_tls_server.verify_certificate_verify
                               ~leaf_der:leaf ~sigalg
                               ~transcript_hash:!transcript_before_cv
                               ~signature)
                        then
                          fail
                            "sqrequest: CertificateVerify signature \
                             invalid");
                   add_transcript msg
               | 20 ->
                   let expected =
                     Bear_tls_server.finished_verify_data
                       ~cipher:st.cipher
                       ~traffic_secret:hs_keys.server_hs_secret
                       ~transcript_hash:
                         (transcript_hash st.cipher !transcript)
                   in
                   let body =
                     String.sub msg 4 (String.length msg - 4)
                   in
                   if not (ct_equal body expected) then
                     fail "sqrequest: server Finished verify failed";
                   add_transcript msg;
                   server_finished := true
               | other ->
                   fail "sqrequest: unexpected handshake type %d" other)
            msgs
      | _ -> fail "sqrequest: unexpected record type %d" typ
    done;
    (* Certificate chain + hostname, strict. A resumed handshake
       sends no certificate: the PSK authenticates the server as
       the same party verified on the ticket-issuing connection.
       If a certificate was sent anyway, verify it as usual. *)
    if not (resumed && !cert_ders = []) then
      (match
         Bear_tls_server.verify_server_chain
           ~anchors_pem:(ca_anchors_pem ()) ~host !cert_ders
       with
       | Ok () -> ()
       | Error e -> raise (Tls_error e));
    (* Application keys from transcript CH..server Finished. *)
    let app_keys =
      Bear_tls_server.derive_application_keys ~cipher:st.cipher
        ~handshake_secret:hs_keys.handshake_secret
        ~transcript_hash:(transcript_hash st.cipher !transcript)
    in
    st.server_app_secret <- app_keys.server_app_secret;
    st.client_app_secret <- app_keys.client_app_secret;
    (* Client flight: CCS, [empty Certificate], Finished — still
       under handshake keys. Held in pending_flight and coalesced
       with the first application write (Bun/BoringSSL shape). *)
    let flight = Buffer.create 128 in
    Buffer.add_string flight ccs_record;
    if !cert_requested then begin
      let cert_msg =
        Bear_tls_server.build_client_certificate
          ~context:!cert_context []
      in
      Buffer.add_string flight (encrypted_record st 22 cert_msg);
      add_transcript cert_msg
    end;
    let client_finished =
      Bear_tls_server.build_finished
        (Bear_tls_server.finished_verify_data ~cipher:st.cipher
           ~traffic_secret:hs_keys.client_hs_secret
           ~transcript_hash:(transcript_hash st.cipher !transcript))
    in
    Buffer.add_string flight (encrypted_record st 22 client_finished);
    st.pending_flight <- Buffer.contents flight;
    (* Resumption master secret over CH..client Finished; tickets
       from this connection (queued or later post-handshake) are
       stored against it. *)
    let resumption_master =
      derive_secret st.cipher
        (master_secret_of ~cipher:st.cipher
           ~handshake_secret:hs_keys.handshake_secret)
        "res master"
        (transcript_hash st.cipher (!transcript @ [ client_finished ]))
    in
    List.iter
      (handle_new_session_ticket ~host ~port ~cipher:st.cipher
         ~resumption_master)
      !pending_tickets;
    (* Switch to application keys. *)
    st.send_aead <-
      Some
        {
          key = app_keys.client_app_key;
          iv = app_keys.client_app_iv;
          seq = 0L;
        };
    st.recv_aead <-
      Some
        {
          key = app_keys.server_app_key;
          iv = app_keys.server_app_iv;
          seq = 0L;
        };
    Ok
      (conn_of_state ~resumed
         ~on_ticket:
           (handle_new_session_ticket ~host ~port ~cipher:st.cipher
              ~resumption_master)
         st)
    end
  with e ->
    (try raw_close () with _ -> ());
    (match e with
     | Tls_error msg -> Error msg
     | Unix.Unix_error (err, _, _) ->
         Error
           ((match err with
             | Unix.ECONNREFUSED -> "ECONNREFUSED: "
             | Unix.ECONNRESET -> "ECONNRESET: "
             | Unix.ETIMEDOUT -> "ETIMEDOUT: "
             | Unix.EHOSTUNREACH -> "EHOSTUNREACH: "
             | Unix.ENETUNREACH -> "ENETUNREACH: "
             | Unix.ENETDOWN -> "ENETDOWN: "
             | _ -> "")
            ^ "sqrequest: " ^ Unix.error_message err)
     | Failure msg -> Error msg
     | Invalid_argument msg -> Error ("sqrequest: " ^ msg)
     | e -> raise e)

(* Connect budget / phase timeouts. A blocking connect with no
   timeout hangs for minutes when the first resolved address is
   blackholed (e.g. an IPv6 route that drops SYNs, seen on
   Colab): the kernel retransmits for ~2 minutes per address,
   tried sequentially. Bun/undici race address families
   (Happy Eyeballs) with a bounded connect timeout; do the
   same: stagger attempts by 250ms, first success wins, total
   budget 30s. Likewise a peer that accepts then never speaks
   (proxy CONNECT / TLS handshake / response head) must not
   block forever: sockets start with a 60s read/write phase
   timeout, raised to the 900s chunk budget once the response
   head is in (see sqrequest perform). Env overrides exist for
   tests. *)
let env_ms name default =
  match Sys.getenv_opt name with
  | Some s -> (
      match int_of_string_opt (String.trim s) with
      | Some n when n > 0 -> float_of_int n /. 1000.
      | _ -> default)
  | None -> default

let connect_budget_s () = env_ms "SQREQUEST_CONNECT_TIMEOUT_MS" 30.
let phase_timeout_s () = env_ms "SQREQUEST_PHASE_TIMEOUT_MS" 60.

let set_fd_timeouts fd secs =
  (try Unix.setsockopt_float fd Unix.SO_RCVTIMEO secs with _ -> ());
  try Unix.setsockopt_float fd Unix.SO_SNDTIMEO secs with _ -> ()

let race_connect ~host addrs =
  let deadline = Unix.gettimeofday () +. connect_budget_s () in
  let pending = ref [] in
  let last_err = ref None in
  let close_pending () =
    List.iter (fun fd -> try Unix.close fd with _ -> ()) !pending;
    pending := []
  in
  let start_attempt ai_addr =
    let fd =
      Unix.socket (Unix.domain_of_sockaddr ai_addr) Unix.SOCK_STREAM 0
    in
    Unix.set_close_on_exec fd;
    Unix.set_nonblock fd;
    match Unix.connect fd ai_addr with
    | () -> `Connected fd
    | exception Unix.Unix_error (Unix.EINPROGRESS, _, _) ->
        pending := fd :: !pending;
        `Pending
    | exception Unix.Unix_error (err, fn, arg) ->
        (try Unix.close fd with _ -> ());
        last_err := Some (err, fn, arg);
        `Failed
  in
  let rec loop addrs next_start =
    let now = Unix.gettimeofday () in
    if now >= deadline then begin
      close_pending ();
      raise
        (Unix.Unix_error
           (Unix.ETIMEDOUT, "connect", host))
    end;
    match addrs with
    | ai :: rest when now >= next_start -> (
        match start_attempt ai.Unix.ai_addr with
        | `Connected fd ->
            close_pending ();
            Unix.clear_nonblock fd;
            fd
        | `Pending -> loop rest (now +. 0.25)
        | `Failed -> loop rest now)
    | _ -> (
        if !pending = [] && addrs = [] then
          match !last_err with
          | Some (err, fn, arg) ->
              raise (Unix.Unix_error (err, fn, arg))
          | None -> fail "sqrequest: cannot connect to %s" host
        else if !pending = [] then
          (* Every started attempt failed fast; start the next
             address now instead of waiting out the stagger. *)
          loop addrs now
        else
          let wait =
            let until_deadline = deadline -. now in
            match addrs with
            | [] -> until_deadline
            | _ -> min until_deadline (max 0. (next_start -. now))
          in
          match Unix.select [] !pending [] wait with
          | exception Unix.Unix_error (Unix.EINTR, _, _) ->
              loop addrs next_start
          | _, writable, _ ->
              let winner = ref None in
              List.iter
                (fun fd ->
                   if List.mem fd writable then
                     match Unix.getsockopt_error fd with
                     | None ->
                         if !winner = None then winner := Some fd
                     | Some err ->
                         last_err := Some (err, "connect", host);
                         pending :=
                           List.filter (fun f -> f <> fd) !pending;
                         try Unix.close fd with _ -> ())
                !pending;
              (match !winner with
               | Some fd ->
                   pending := List.filter (fun f -> f <> fd) !pending;
                   close_pending ();
                   Unix.clear_nonblock fd;
                   fd
               | None -> loop addrs next_start))
  in
  loop addrs 0.

(* Direct TCP + TLS to [host:port]. *)
let connect ~host ~port =
  try
    let addrs =
      try
        Unix.getaddrinfo host (string_of_int port)
          [ Unix.AI_SOCKTYPE Unix.SOCK_STREAM ]
      with Unix.Unix_error _ ->
        fail "ENOTFOUND: sqrequest: cannot resolve %s" host
    in
    if addrs = [] then fail "ENOTFOUND: sqrequest: cannot resolve %s" host;
    let fd = race_connect ~host addrs in
    set_fd_timeouts fd (phase_timeout_s ());
    let closed = ref false in
    (match
       connect_over ~host ~port
      ~raw_read:(fun buf off len -> Unix.read fd buf off len)
      ~raw_write_all:
        (fun s ->
          let b = Bytes.unsafe_of_string s in
          let rec go off =
            if off < Bytes.length b then
              go (off + Unix.write fd b off (Bytes.length b - off))
          in
          go 0)
         ~raw_close:
           (fun () ->
             if not !closed then begin
               closed := true;
               try Unix.close fd with _ -> ()
             end)
     with
     | Ok c ->
         Ok
           {
             c with
             set_read_timeout = (fun secs -> set_fd_timeouts fd secs);
           }
     | Error e -> Error e)
  with
  | Tls_error msg -> Error msg
  | Unix.Unix_error (err, _, _) ->
      Error
        ((match err with
          | Unix.ECONNREFUSED -> "ECONNREFUSED: "
          | Unix.ECONNRESET -> "ECONNRESET: "
          | Unix.ETIMEDOUT | Unix.EAGAIN | Unix.EWOULDBLOCK ->
              "ETIMEDOUT: "
          | Unix.EHOSTUNREACH -> "EHOSTUNREACH: "
          | Unix.ENETUNREACH -> "ENETUNREACH: "
          | Unix.ENETDOWN -> "ENETDOWN: "
          | _ -> "")
         ^ "sqrequest: " ^ Unix.error_message err)
  | Failure msg -> Error msg
