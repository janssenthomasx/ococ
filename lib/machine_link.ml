(* Machine link: join strings, Noise XX handshake, framed transport,
   WebSocket carrier and the home-side machine registry with fs RPC,
   aligned with opencode packages/core/src/machine/{join,noise,frames,
   link,identity,machines,wire}.ts and
   packages/server/src/handlers/machine.ts (link endpoint + file
   read/list). X25519/Ed25519 go through the openssl CLI with raw
   32-byte keys wrapped in their fixed DER prefixes (identity.ts);
   AES-256-GCM and SHA-1 (WebSocket accept) are pure OCaml. *)

exception Refused
exception Closed

let protocol_min = 3
let protocol_max = 4
let worker_version = "0.2.0"
let link_path = "/api/experimental/machine/link"
let invite_ttl_ms = 5 * 60 * 1000
let handshake_deadline_s = 10.0
let max_handshakes = 32
let close_code = 1008

(* --- bytes / base64url --- *)

let random_bytes count =
  let fd = Unix.openfile "/dev/urandom" [ Unix.O_RDONLY ] 0 in
  let bytes = Bytes.create count in
  let rec fill offset =
    if offset < count then
      fill (offset + Unix.read fd bytes offset (count - offset))
  in
  fill 0;
  Unix.close fd;
  Bytes.to_string bytes

let b64url_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"

let base64url_encode text =
  let buf = Buffer.create ((String.length text + 2) / 3 * 4) in
  let rec go i =
    if i < String.length text then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < String.length text then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < String.length text then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf b64url_alphabet.[a lsr 2];
      Buffer.add_char buf b64url_alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length text then
        Buffer.add_char buf b64url_alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length text then
        Buffer.add_char buf b64url_alphabet.[c land 63];
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let base64url_decode text =
  let value c =
    match String.index_opt b64url_alphabet c with Some i -> i | None -> -1
  in
  let buf = Buffer.create (String.length text * 3 / 4 + 3) in
  let rec go i acc bits =
    if i >= String.length text then Some (Buffer.contents buf)
    else
      let v = value text.[i] in
      if v < 0 then None
      else begin
        let acc = (acc lsl 6) lor v and bits = bits + 6 in
        if bits >= 8 then begin
          let bits = bits - 8 in
          Buffer.add_char buf (Char.chr ((acc lsr bits) land 0xff));
          go (i + 1) (acc land ((1 lsl bits) - 1)) bits
        end
        else go (i + 1) acc bits
      end
  in
  go 0 0 0

let base64_encode text =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length text + 2) / 3 * 4) in
  let rec go i =
    if i < String.length text then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < String.length text then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < String.length text then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < String.length text then
           alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < String.length text then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let base64_decode text =
  match Http_server.base64_decode text with
  | Some bytes -> Some bytes
  | None -> None

let sha256 = Provider_bedrock.sha256_raw
let hmac_sha256 = Provider_bedrock.hmac_sha256

let constant_time_equal a b =
  String.length a = String.length b
  &&
  let diff = ref 0 in
  String.iteri (fun i c -> diff := !diff lor (Char.code c lxor Char.code b.[i])) a;
  !diff = 0

(* --- SHA-1 (RFC 6455 accept key only) --- *)

let sha1 text =
  let h =
    [| 0x67452301l; 0xefcdab89l; 0x98badcfel; 0x10325476l; 0xc3d2e1f0l |]
  in
  let length = String.length text in
  let padded_length = ((length + 9 + 63) / 64) * 64 in
  let padded = Bytes.make padded_length '\000' in
  Bytes.blit_string text 0 padded 0 length;
  Bytes.set padded length '\128';
  let bit_length = Int64.mul (Int64.of_int length) 8L in
  for i = 0 to 7 do
    Bytes.set padded
      (padded_length - 1 - i)
      (Char.chr
         (Int64.to_int
            (Int64.logand (Int64.shift_right_logical bit_length (i * 8)) 0xffL)))
  done;
  let rotl x n = Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n)) in
  let w = Array.make 80 0l in
  for block = 0 to padded_length / 64 - 1 do
    for i = 0 to 15 do
      let o = (block * 64) + (i * 4) in
      w.(i) <-
        Int32.logor
          (Int32.shift_left (Int32.of_int (Char.code (Bytes.get padded o))) 24)
          (Int32.logor
             (Int32.shift_left (Int32.of_int (Char.code (Bytes.get padded (o + 1)))) 16)
             (Int32.logor
                (Int32.shift_left (Int32.of_int (Char.code (Bytes.get padded (o + 2)))) 8)
                (Int32.of_int (Char.code (Bytes.get padded (o + 3))))))
    done;
    for i = 16 to 79 do
      w.(i) <- rotl (Int32.logxor w.(i - 3) (Int32.logxor w.(i - 8) (Int32.logxor w.(i - 14) w.(i - 16)))) 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) and e = ref h.(4) in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          (Int32.logor (Int32.logand !b !c) (Int32.logand (Int32.lognot !b) !d), 0x5a827999l)
        else if i < 40 then (Int32.logxor !b (Int32.logxor !c !d), 0x6ed9eba1l)
        else if i < 60 then
          ( Int32.logor (Int32.logand !b !c)
              (Int32.logor (Int32.logand !b !d) (Int32.logand !c !d)),
            0x8f1bbcdcl )
        else (Int32.logxor !b (Int32.logxor !c !d), 0xca62c1d6l)
      in
      let tmp = Int32.add (rotl !a 5) (Int32.add f (Int32.add !e (Int32.add k w.(i)))) in
      e := !d;
      d := !c;
      c := rotl !b 30;
      b := !a;
      a := tmp
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e
  done;
  let out = Bytes.create 20 in
  Array.iteri
    (fun i word ->
      for j = 0 to 3 do
        Bytes.set out
          ((i * 4) + j)
          (Char.chr
             (Int32.to_int
                (Int32.logand (Int32.shift_right_logical word ((3 - j) * 8)) 0xffl)))
      done)
    h;
  Bytes.to_string out

(* --- openssl raw-key operations (identity.ts / x25519.ts) --- *)

let run_openssl args ~stdin =
  let in_r, in_w = Unix.pipe () in
  let out_r, out_w = Unix.pipe () in
  let err_r, err_w = Unix.pipe () in
  List.iter Unix.set_close_on_exec [ in_w; out_r; err_r ];
  match
    (try
       Ok (Unix.create_process "openssl" (Array.of_list ("openssl" :: args)) in_r out_w err_w)
     with Unix.Unix_error _ -> Error ())
  with
  | Error () ->
      List.iter (fun fd -> try Unix.close fd with _ -> ()) [ in_r; in_w; out_r; out_w; err_r; err_w ];
      None
  | Ok pid ->
      Unix.close in_r;
      Unix.close out_w;
      Unix.close err_w;
      (try Http_server.write_all in_w stdin with _ -> ());
      Unix.close in_w;
      let read_all fd =
        let buf = Buffer.create 4096 in
        let chunk = Bytes.create 4096 in
        let rec loop () =
          match Unix.read fd chunk 0 (Bytes.length chunk) with
          | 0 -> ()
          | n ->
              Buffer.add_subbytes buf chunk 0 n;
              loop ()
        in
        (try loop () with Unix.Unix_error _ -> ());
        Buffer.contents buf
      in
      let stdout = read_all out_r in
      Unix.close out_r;
      ignore (read_all err_r);
      Unix.close err_r;
      let _, status = Unix.waitpid [] pid in
      (match status with Unix.WEXITED 0 -> Some stdout | _ -> None)

let with_temp_file contents f =
  let path, oc = Filename.open_temp_file "opencode-machine-" ".der" in
  Unix.chmod path 0o600;
  output_string oc contents;
  close_out oc;
  let result = try f path with exn -> (try Unix.unlink path with _ -> ()); raise exn in
  (try Unix.unlink path with _ -> ());
  result

let hex_bytes hex =
  let buf = Buffer.create (String.length hex / 2) in
  for i = 0 to String.length hex / 2 - 1 do
    Buffer.add_char buf (Char.chr (int_of_string ("0x" ^ String.sub hex (i * 2) 2)))
  done;
  Buffer.contents buf

(* identity.ts fixed DER prefixes around a raw 32-byte seed/key. *)
let ed25519_pkcs8 = hex_bytes "302e020100300506032b657004220420"
let ed25519_spki = hex_bytes "302a300506032b6570032100"
let x25519_pkcs8 = hex_bytes "302e020100300506032b656e04220420"
let x25519_spki = hex_bytes "302a300506032b656e032100"

let derive_public ~pkcs8 ~spki private_key =
  if String.length private_key <> 32 then None
  else
    with_temp_file (pkcs8 ^ private_key) (fun path ->
        match
          run_openssl
            [ "pkey"; "-inform"; "DER"; "-in"; path; "-pubout"; "-outform"; "DER" ]
            ~stdin:""
        with
        | Some der when String.length der = String.length spki + 32 ->
            Some (String.sub der (String.length spki) 32)
        | _ -> None)

type key_pair = { public_key : string; private_key : string }

let x25519_key_pair private_key =
  match derive_public ~pkcs8:x25519_pkcs8 ~spki:x25519_spki private_key with
  | Some public_key -> Some { public_key; private_key }
  | None -> None

let x25519_generate () = x25519_key_pair (random_bytes 32)

let x25519_shared ~private_key ~public_key =
  if String.length private_key <> 32 || String.length public_key <> 32 then None
  else
    with_temp_file (x25519_pkcs8 ^ private_key) (fun key_path ->
        with_temp_file (x25519_spki ^ public_key) (fun peer_path ->
            match
              run_openssl
                [ "pkeyutl"; "-derive"; "-inkey"; key_path; "-keyform"; "DER";
                  "-peerkey"; peer_path; "-peerform"; "DER" ]
                ~stdin:""
            with
            | Some shared when String.length shared = 32 ->
                (* noise.ts refuses all-zero low-order outputs. *)
                if String.for_all (fun c -> c = '\000') shared then None
                else Some shared
            | _ -> None))

type identity = { seed : string; public_key : string }

let identity_of_seed seed =
  if String.length seed <> 32 then None
  else
    match derive_public ~pkcs8:ed25519_pkcs8 ~spki:ed25519_spki seed with
    | Some public_key -> Some { seed; public_key }
    | None -> None

let identity_generate () = identity_of_seed (random_bytes 32)

let identity_sign (identity : identity) message =
  with_temp_file (ed25519_pkcs8 ^ identity.seed) (fun key_path ->
      with_temp_file message (fun message_path ->
          run_openssl
            [ "pkeyutl"; "-sign"; "-inkey"; key_path; "-keyform"; "DER";
              "-rawin"; "-in"; message_path ]
            ~stdin:""))

let identity_verify ~public_key message signature =
  if String.length public_key <> 32 || String.length signature <> 64 then false
  else
    with_temp_file (ed25519_spki ^ public_key) (fun key_path ->
        with_temp_file message (fun message_path ->
            with_temp_file signature (fun sig_path ->
                match
                  run_openssl
                    [ "pkeyutl"; "-verify"; "-pubin"; "-inkey"; key_path;
                      "-keyform"; "DER"; "-rawin"; "-in"; message_path;
                      "-sigfile"; sig_path ]
                    ~stdin:""
                with
                | Some _ -> true
                | None -> false)))

(* --- AES-256-GCM (noise.ts section 12.3) --- *)

let gf_mul a b =
  let rec go a b acc =
    if b = 0 then acc
    else
      let acc = if b land 1 = 1 then acc lxor a else acc in
      let a = if a land 0x80 <> 0 then ((a lsl 1) land 0xff) lxor 0x1b else (a lsl 1) land 0xff in
      go a (b lsr 1) acc
  in
  go a b 0

let aes_sbox =
  let inverse =
    Array.init 256 (fun a ->
        if a = 0 then 0
        else begin
          let rec pow base exp acc =
            if exp = 0 then acc
            else pow (gf_mul base base) (exp lsr 1) (if exp land 1 = 1 then gf_mul acc base else acc)
          in
          pow a 254 1
        end)
  in
  Array.init 256 (fun i ->
      let x = inverse.(i) in
      let rotl v n = ((v lsl n) lor (v lsr (8 - n))) land 0xff in
      x lxor rotl x 1 lxor rotl x 2 lxor rotl x 3 lxor rotl x 4 lxor 0x63)

let aes256_round_keys key =
  let w = Array.make 60 0 in
  for i = 0 to 7 do
    w.(i) <-
      (Char.code key.[i * 4] lsl 24)
      lor (Char.code key.[(i * 4) + 1] lsl 16)
      lor (Char.code key.[(i * 4) + 2] lsl 8)
      lor Char.code key.[(i * 4) + 3]
  done;
  let rcon = [| 1; 2; 4; 8; 16; 32; 64 |] in
  let sub_word word =
    (aes_sbox.((word lsr 24) land 0xff) lsl 24)
    lor (aes_sbox.((word lsr 16) land 0xff) lsl 16)
    lor (aes_sbox.((word lsr 8) land 0xff) lsl 8)
    lor aes_sbox.(word land 0xff)
  in
  for i = 8 to 59 do
    let temp =
      if i mod 8 = 0 then
        sub_word (((w.(i - 1) lsl 8) lor (w.(i - 1) lsr 24)) land 0xffffffff)
        lxor (rcon.((i / 8) - 1) lsl 24)
      else if i mod 8 = 4 then sub_word w.(i - 1)
      else w.(i - 1)
    in
    w.(i) <- w.(i - 8) lxor temp
  done;
  w

let aes256_encrypt_block round_keys block =
  let state = Array.init 16 (fun i -> Char.code block.[i]) in
  let add_round round =
    for col = 0 to 3 do
      let word = round_keys.((round * 4) + col) in
      for row = 0 to 3 do
        state.((col * 4) + row) <-
          state.((col * 4) + row) lxor ((word lsr (24 - (row * 8))) land 0xff)
      done
    done
  in
  let sub_bytes () =
    for i = 0 to 15 do
      state.(i) <- aes_sbox.(state.(i))
    done
  in
  let shift_rows () =
    let old = Array.copy state in
    for row = 0 to 3 do
      for col = 0 to 3 do
        state.((col * 4) + row) <- old.((((col + row) mod 4) * 4) + row)
      done
    done
  in
  let mix_columns () =
    for col = 0 to 3 do
      let a = state.(col * 4) and b = state.((col * 4) + 1) in
      let c = state.((col * 4) + 2) and d = state.((col * 4) + 3) in
      state.(col * 4) <- gf_mul a 2 lxor gf_mul b 3 lxor c lxor d;
      state.((col * 4) + 1) <- a lxor gf_mul b 2 lxor gf_mul c 3 lxor d;
      state.((col * 4) + 2) <- a lxor b lxor gf_mul c 2 lxor gf_mul d 3;
      state.((col * 4) + 3) <- gf_mul a 3 lxor b lxor c lxor gf_mul d 2
    done
  in
  add_round 0;
  for round = 1 to 13 do
    sub_bytes ();
    shift_rows ();
    mix_columns ();
    add_round round
  done;
  sub_bytes ();
  shift_rows ();
  add_round 14;
  String.init 16 (fun i -> Char.chr state.(i))

(* GHASH over GF(2^128), polynomial x^128 + x^7 + x^2 + x + 1. *)
let ghash_mul x y =
  let get_bit s i =
    (Char.code s.[i / 8] lsr (7 - (i mod 8))) land 1
  in
  let z = Bytes.make 16 '\000' in
  let v = Bytes.of_string y in
  for i = 0 to 127 do
    if get_bit x i = 1 then
      for j = 0 to 15 do
        Bytes.set z j (Char.chr (Char.code (Bytes.get z j) lxor Char.code (Bytes.get v j)))
      done;
    let lsb = Char.code (Bytes.get v 15) land 1 in
    for j = 15 downto 1 do
      Bytes.set v j
        (Char.chr
           ((Char.code (Bytes.get v j) lsr 1)
            lor ((Char.code (Bytes.get v (j - 1)) land 1) lsl 7)))
    done;
    Bytes.set v 0 (Char.chr (Char.code (Bytes.get v 0) lsr 1));
    if lsb = 1 then
      Bytes.set v 0 (Char.chr (Char.code (Bytes.get v 0) lxor 0xe1))
  done;
  Bytes.to_string z

let ghash h data =
  let rec go offset acc =
    if offset >= String.length data then acc
    else begin
      let block = Bytes.make 16 '\000' in
      let take = min 16 (String.length data - offset) in
      Bytes.blit_string data offset block 0 take;
      let xored =
        String.init 16 (fun i ->
            Char.chr (Char.code acc.[i] lxor Char.code (Bytes.get block i)))
      in
      go (offset + 16) (ghash_mul xored h)
    end
  in
  go 0 (String.make 16 '\000')

let xor_bytes a b =
  String.init (String.length a) (fun i -> Char.chr (Char.code a.[i] lxor Char.code b.[i]))

let gcm_crypt round_keys nonce data =
  let counter = Bytes.of_string (nonce ^ "\000\000\000\002") in
  let buf = Buffer.create (String.length data) in
  let rec go offset =
    if offset < String.length data then begin
      let keystream = aes256_encrypt_block round_keys (Bytes.to_string counter) in
      let take = min 16 (String.length data - offset) in
      for i = 0 to take - 1 do
        Buffer.add_char buf
          (Char.chr (Char.code data.[offset + i] lxor Char.code keystream.[i]))
      done;
      (* inc32 *)
      let value =
        (Char.code (Bytes.get counter 12) lsl 24)
        lor (Char.code (Bytes.get counter 13) lsl 16)
        lor (Char.code (Bytes.get counter 14) lsl 8)
        lor Char.code (Bytes.get counter 15)
      in
      let value = (value + 1) land 0xffffffff in
      for i = 0 to 3 do
        Bytes.set counter (12 + i) (Char.chr ((value lsr (24 - (i * 8))) land 0xff))
      done;
      go (offset + 16)
    end
  in
  go 0;
  Buffer.contents buf

let gcm_tag round_keys nonce ad ciphertext =
  let h = aes256_encrypt_block round_keys (String.make 16 '\000') in
  let lengths = Bytes.make 16 '\000' in
  let put_bits offset bits =
    for i = 0 to 7 do
      Bytes.set lengths (offset + 7 - i)
        (Char.chr ((bits lsr (i * 8)) land 0xff))
    done
  in
  put_bits 0 (String.length ad * 8);
  put_bits 8 (String.length ciphertext * 8);
  (* GHASH(ad || pad || ciphertext || pad || lengths) in one pass:
     ghash pads each segment boundary to 16 bytes. *)
  let padded text =
    let rem = String.length text mod 16 in
    if rem = 0 then text else text ^ String.make (16 - rem) '\000'
  in
  let digest = ghash h (padded ad ^ padded ciphertext ^ Bytes.to_string lengths) in
  xor_bytes digest (aes256_encrypt_block round_keys (nonce ^ "\000\000\000\001"))

let aes_gcm_encrypt ~key ~nonce ~ad plaintext =
  let round_keys = aes256_round_keys key in
  let ciphertext = gcm_crypt round_keys nonce plaintext in
  ciphertext ^ gcm_tag round_keys nonce ad ciphertext

let aes_gcm_decrypt ~key ~nonce ~ad ciphertext =
  if String.length ciphertext < 16 then None
  else begin
    let body = String.sub ciphertext 0 (String.length ciphertext - 16) in
    let tag = String.sub ciphertext (String.length ciphertext - 16) 16 in
    let round_keys = aes256_round_keys key in
    if constant_time_equal tag (gcm_tag round_keys nonce ad body) then
      Some (gcm_crypt round_keys nonce body)
    else None
  end

(* --- join string (join.ts) --- *)

module Join = struct
  let prefix = "ocjoin_"
  let max_length = 4096

  type value = {
    home : string;
    secret : string;
    expires : int;
    reach : Json.t list;
  }

  let encode value =
    let wire =
      Json.Object
        [
          ("v", Json.Number "1");
          ("home", Json.String (base64url_encode value.home));
          ("secret", Json.String (base64url_encode value.secret));
          ("expires", Json.Number (string_of_int value.expires));
          ("reach", Json.Array value.reach);
        ]
    in
    prefix ^ base64url_encode (Json.to_string wire)

  let encoded_length ~reach ~expires =
    String.length
      (encode
         { home = String.make 32 '\000'; secret = String.make 32 '\000'; expires; reach })

  let decode_reach_entry entry =
    match Json.find "type" entry with
    | Some (Json.String "url") -> (
        match Json.find "url" entry with
        | Some (Json.String _) -> Some entry
        | _ -> None)
    | Some (Json.String "iroh") -> Some entry
    | _ -> None

  let decode text =
    if
      String.length text > max_length
      || String.length text < String.length prefix
      || String.sub text 0 (String.length prefix) <> prefix
    then None
    else
      let encoded =
        String.sub text (String.length prefix)
          (String.length text - String.length prefix)
      in
      match base64url_decode encoded with
      | None -> None
      | Some bytes ->
          (* Only canonical base64url passes (join.ts). *)
          if base64url_encode bytes <> encoded then None
          else
            match Json.parse bytes with
            | Error _ -> None
            | Ok wire -> (
                let key name =
                  match Json.find name wire with
                  | Some (Json.String encoded) -> (
                      match base64url_decode encoded with
                      | Some raw when String.length raw = 32 -> Some raw
                      | _ -> None)
                  | _ -> None
                in
                match
                  ( Json.find "v" wire,
                    key "home",
                    key "secret",
                    Json.find "expires" wire,
                    Json.find "reach" wire )
                with
                | Some (Json.Number "1"), Some home, Some secret,
                  Some expires_json, Some (Json.Array reach) -> (
                    match Json.as_int expires_json with
                    | Some expires when expires >= 0 ->
                        Some
                          {
                            home;
                            secret;
                            expires;
                            reach = List.filter_map decode_reach_entry reach;
                          }
                    | _ -> None)
                | _ -> None)
end

(* --- Noise_XX_25519_AESGCM_SHA256 (noise.ts) --- *)

module Noise = struct
  type failure = Wrong_step | Bad_message | Too_long | Bad_key | Bad_nonce

  let max_message = 65_535
  let tag_length = 16
  let protocol_name = "Noise_XX_25519_AESGCM_SHA256"

  type cipher_state = {
    mutable key : string option;
    mutable nonce : int64;
    mutable failed : bool;
  }

  let cipher_state key = { key; nonce = 0L; failed = false }

  let nonce_bytes n =
    let bytes = Bytes.make 12 '\000' in
    for i = 0 to 7 do
      Bytes.set bytes (11 - i)
        (Char.chr (Int64.to_int (Int64.logand (Int64.shift_right_logical n (i * 8)) 0xffL)))
    done;
    Bytes.to_string bytes

  let cipher_encrypt state ad plaintext =
    match state.key with
    | None -> Ok plaintext
    | Some key ->
        if state.failed || state.nonce = Int64.min_int then Error Wrong_step
        else if String.length plaintext + tag_length > max_message then begin
          state.failed <- true;
          state.nonce <- Int64.succ state.nonce;
          Error Too_long
        end
        else begin
          let out =
            aes_gcm_encrypt ~key ~nonce:(nonce_bytes state.nonce) ~ad plaintext
          in
          state.nonce <- Int64.succ state.nonce;
          Ok out
        end

  let cipher_decrypt state ad ciphertext =
    match state.key with
    | None -> Ok ciphertext
    | Some key ->
        if state.failed || state.nonce = Int64.min_int then Error Wrong_step
        else if String.length ciphertext > max_message then begin
          state.failed <- true;
          state.nonce <- Int64.succ state.nonce;
          Error Too_long
        end
        else begin
          let result =
            aes_gcm_decrypt ~key ~nonce:(nonce_bytes state.nonce) ~ad ciphertext
          in
          state.nonce <- Int64.succ state.nonce;
          match result with
          | Some plaintext -> Ok plaintext
          | None ->
              state.failed <- true;
              Error Bad_message
        end

  let cipher_rekey state =
    match state.key with
    | None -> ()
    | Some key ->
        let out =
          aes_gcm_encrypt ~key ~nonce:(nonce_bytes (-1L)) ~ad:""
            (String.make 32 '\000')
        in
        state.key <- Some (String.sub out 0 32)

  type transport = { send_state : cipher_state; receive_state : cipher_state }

  let transport_encrypt transport plaintext =
    cipher_encrypt transport.send_state "" plaintext

  let transport_decrypt transport ciphertext =
    cipher_decrypt transport.receive_state "" ciphertext

  let transport_rekey_send transport = cipher_rekey transport.send_state
  let transport_rekey_receive transport = cipher_rekey transport.receive_state

  type snapshot = {
    send_key : string;
    send_nonce : int64;
    receive_key : string;
    receive_nonce : int64;
  }

  let transport_snapshot transport =
    match (transport.send_state.key, transport.receive_state.key) with
    | Some send_key, Some receive_key
      when (not transport.send_state.failed)
           && (not transport.receive_state.failed)
           && transport.send_state.nonce >= 0L
           && transport.receive_state.nonce >= 0L ->
        Ok
          {
            send_key;
            send_nonce = transport.send_state.nonce;
            receive_key;
            receive_nonce = transport.receive_state.nonce;
          }
    | _ -> Error Wrong_step

  let restore_transport snapshot =
    if String.length snapshot.send_key <> 32 || String.length snapshot.receive_key <> 32
    then Error Bad_key
    else if snapshot.send_nonce < 0L || snapshot.receive_nonce < 0L then
      Error Bad_nonce
    else
      Ok
        {
          send_state =
            { key = Some snapshot.send_key; nonce = snapshot.send_nonce; failed = false };
          receive_state =
            {
              key = Some snapshot.receive_key;
              nonce = snapshot.receive_nonce;
              failed = false;
            };
        }

  let hkdf chaining_key input =
    let temp = hmac_sha256 ~key:chaining_key input in
    let output1 = hmac_sha256 ~key:temp "\001" in
    let output2 = hmac_sha256 ~key:temp (output1 ^ "\002") in
    (output1, output2)

  type handshake = {
    initiator : bool;
    static : key_pair;
    ephemeral : key_pair;
    mutable h : string;
    mutable ck : string;
    mutable cipher : cipher_state;
    mutable remote_ephemeral : string option;
    mutable remote_static : string option;
    mutable step : int;
    mutable taken : bool;
    mutable failed : bool;
  }

  let pattern = [| [ "e" ]; [ "e"; "ee"; "s"; "es" ]; [ "s"; "se" ] |]

  let handshake_create ~initiator ~prologue ~(static : key_pair) ?(ephemeral : key_pair option) () =
    if
      String.length static.public_key <> 32
      || String.length static.private_key <> 32
      || (match ephemeral with
          | Some pair ->
              String.length pair.public_key <> 32
              || String.length pair.private_key <> 32
          | None -> false)
    then Error Bad_key
    else
      match (match ephemeral with Some pair -> Some pair | None -> x25519_generate ()) with
      | None -> Error Bad_key
      | Some ephemeral ->
          let h = protocol_name ^ String.make (32 - String.length protocol_name) '\000' in
          let hs =
            {
              initiator;
              static;
              ephemeral;
              h;
              ck = h;
              cipher = cipher_state None;
              remote_ephemeral = None;
              remote_static = None;
              step = 0;
              taken = false;
              failed = false;
            }
          in
          hs.h <- sha256 (hs.h ^ prologue);
          Ok hs

  let mix_hash hs data = hs.h <- sha256 (hs.h ^ data)

  let mix_key hs input =
    let chaining, temp = hkdf hs.ck input in
    hs.ck <- chaining;
    hs.cipher <- cipher_state (Some temp)

  let encrypt_and_hash hs plaintext =
    match cipher_encrypt hs.cipher hs.h plaintext with
    | Ok ciphertext ->
        mix_hash hs ciphertext;
        Ok ciphertext
    | Error _ as error -> error

  let decrypt_and_hash hs ciphertext =
    match cipher_decrypt hs.cipher hs.h ciphertext with
    | Ok plaintext ->
        mix_hash hs ciphertext;
        Ok plaintext
    | Error _ as error -> error

  let mix_dh hs token =
    let local_kind = if hs.initiator then token.[0] else token.[1] in
    let remote_kind = if hs.initiator then token.[1] else token.[0] in
    let remote =
      if remote_kind = 'e' then hs.remote_ephemeral else hs.remote_static
    in
    match remote with
    | None -> Error Bad_message
    | Some remote_key -> (
        let local = if local_kind = 'e' then hs.ephemeral else hs.static in
        match x25519_shared ~private_key:local.private_key ~public_key:remote_key with
        | None -> Error Bad_message
        | Some shared ->
            mix_key hs shared;
            Ok ())

  let turn hs writing =
    (not hs.failed) && hs.step < 3
    && (hs.step mod 2 = 0) = (hs.initiator = writing)

  let guard hs result =
    (match result with Error _ -> hs.failed <- true | Ok _ -> ());
    result

  let write hs payload =
    guard hs
      (if not (turn hs true) then Error Wrong_step
       else begin
         let parts = ref [] in
         let rec tokens = function
           | [] -> encrypt_and_hash hs payload
           | "e" :: rest ->
               parts := hs.ephemeral.public_key :: !parts;
               mix_hash hs hs.ephemeral.public_key;
               tokens rest
           | "s" :: rest -> (
               match encrypt_and_hash hs hs.static.public_key with
               | Ok encrypted ->
                   parts := encrypted :: !parts;
                   tokens rest
               | Error _ as error -> error)
           | token :: rest -> (
               match mix_dh hs token with
               | Ok () -> tokens rest
               | Error _ as error -> error)
         in
         match tokens pattern.(hs.step) with
         | Error _ as error -> error
         | Ok encrypted_payload ->
             let message =
               String.concat "" (List.rev (encrypted_payload :: !parts))
             in
             if String.length message > max_message then Error Too_long
             else begin
               hs.step <- hs.step + 1;
               Ok message
             end
       end)

  let read hs message =
    guard hs
      (if not (turn hs false) then Error Wrong_step
       else if String.length message > max_message then Error Too_long
       else begin
         let offset = ref 0 in
         let rec tokens = function
           | [] ->
               decrypt_and_hash hs
                 (String.sub message !offset (String.length message - !offset))
           | "e" :: rest ->
               if String.length message - !offset < 32 then Error Bad_message
               else begin
                 let remote = String.sub message !offset 32 in
                 hs.remote_ephemeral <- Some remote;
                 offset := !offset + 32;
                 mix_hash hs remote;
                 tokens rest
               end
           | "s" :: rest ->
               let length = 32 + (if hs.cipher.key <> None then tag_length else 0) in
               if String.length message - !offset < length then Error Bad_message
               else begin
                 let encrypted = String.sub message !offset length in
                 offset := !offset + length;
                 match decrypt_and_hash hs encrypted with
                 | Ok remote ->
                     hs.remote_static <- Some remote;
                     tokens rest
                 | Error _ as error -> error
               end
           | token :: rest -> (
               match mix_dh hs token with
               | Ok () -> tokens rest
               | Error _ as error -> error)
         in
         match tokens pattern.(hs.step) with
         | Ok payload ->
             hs.step <- hs.step + 1;
             Ok payload
         | Error _ as error -> error
       end)

  let remote_static hs = if hs.failed then None else hs.remote_static
  let hash hs = if hs.failed then None else Some hs.h

  let split hs =
    guard hs
      (if hs.failed || hs.taken || hs.step < 3 then Error Wrong_step
       else begin
         hs.taken <- true;
         let initiator_to_responder, responder_to_initiator = hkdf hs.ck "" in
         Ok
           {
             send_state =
               cipher_state
                 (Some
                    (if hs.initiator then initiator_to_responder
                     else responder_to_initiator));
             receive_state =
               cipher_state
                 (Some
                    (if hs.initiator then responder_to_initiator
                     else initiator_to_responder));
           }
       end)
end

(* --- frames (frames.ts) --- *)

type carrier = {
  send : string -> unit;
  receive : unit -> string option;
  describe : (unit -> Json.t) option;
}

let min_frame = 16
let max_frame = 65_535
let piece_length = max_frame - min_frame - 1
let max_message = 160 * 1024 * 1024
let rekey_interval = 1 lsl 20

type ciphers = {
  transport : Noise.transport;
  interval : int;
  mutable sent : int;
  mutable received : int;
  send_mutex : Mutex.t;
  receive_mutex : Mutex.t;
  (* Hibernation persist hooks (link.ts open): called in the same
     synchronous step as the cipher change, with the plaintext, so a
     saved state never holds a nonce already used. *)
  mutable on_encrypt : (string -> unit) option;
  mutable on_decrypt : (string -> unit) option;
}

let make_ciphers ?(interval = rekey_interval) ?(sent = 0) ?(received = 0) transport =
  {
    transport;
    interval;
    sent;
    received;
    send_mutex = Mutex.create ();
    receive_mutex = Mutex.create ();
    on_encrypt = None;
    on_decrypt = None;
  }

let cipher_encrypt ciphers plaintext =
  match Noise.transport_encrypt ciphers.transport plaintext with
  | Ok ciphertext ->
      ciphers.sent <- ciphers.sent + 1;
      if ciphers.sent mod ciphers.interval = 0 then
        Noise.transport_rekey_send ciphers.transport;
      (match ciphers.on_encrypt with
       | Some hook -> (try hook plaintext with _ -> ())
       | None -> ());
      Ok ciphertext
  | Error _ as error -> error

let cipher_decrypt ciphers ciphertext =
  match Noise.transport_decrypt ciphers.transport ciphertext with
  | Ok plaintext ->
      ciphers.received <- ciphers.received + 1;
      if ciphers.received mod ciphers.interval = 0 then
        Noise.transport_rekey_receive ciphers.transport;
      (match ciphers.on_decrypt with
       | Some hook -> (try hook plaintext with _ -> ())
       | None -> ());
      Ok plaintext
  | Error _ as error -> error

let frame_continues frame = String.length frame > 0 && frame.[0] = '\001'

let write_frames carrier ciphers message =
  if String.length message > max_message then raise Refused;
  Mutex.lock ciphers.send_mutex;
  (try
     let rec go offset =
       let take = min piece_length (String.length message - offset) in
       let final = offset + piece_length >= String.length message in
       let frame =
         String.make 1 (if final then '\000' else '\001')
         ^ String.sub message offset take
       in
       (match cipher_encrypt ciphers frame with
        | Ok ciphertext -> carrier.send ciphertext
        | Error _ -> raise Refused);
       if not final then go (offset + piece_length)
     in
     go 0
   with exn ->
     Mutex.unlock ciphers.send_mutex;
     raise exn);
  Mutex.unlock ciphers.send_mutex

let read_frames carrier ciphers =
  Mutex.lock ciphers.receive_mutex;
  let result =
    try
      let pieces = ref [] in
      let size = ref 0 in
      let rec go () =
        match carrier.receive () with
        | None -> raise Closed
        | Some ciphertext -> (
            match cipher_decrypt ciphers ciphertext with
            | Error _ -> raise Refused
            | Ok frame ->
                if String.length frame = 0 then raise Refused;
                let tag = Char.code frame.[0] in
                if
                  tag <> 0
                  && (tag <> 1 || String.length frame <> piece_length + 1)
                then raise Refused;
                size := !size + String.length frame - 1;
                if !size > max_message then raise Refused;
                pieces :=
                  String.sub frame 1 (String.length frame - 1) :: !pieces;
                if tag = 0 then String.concat "" (List.rev !pieces) else go ())
      in
      Ok (go ())
    with exn -> Error exn
  in
  Mutex.unlock ciphers.receive_mutex;
  match result with Ok message -> message | Error exn -> raise exn

(* --- link handshake (link.ts) --- *)

let prologue = "opencode-link-v1"
let home_label = "opencode-link-v1/home:"
let machine_label = "opencode-link-v1/machine:"

let valid_machine_name name =
  let len = String.length name in
  len >= 2 && len <= 63 && name <> "local"
  && name.[0] >= 'a' && name.[0] <= 'z'
  && String.for_all
       (fun c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-')
       name

let welcome_name machine =
  if valid_machine_name machine then machine
  else begin
    let slug =
      String.map
        (fun c ->
          let c = Char.lowercase_ascii c in
          if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-' then c
          else '-')
        machine
    in
    let candidate =
      let slug =
        if slug <> "" && slug.[0] >= 'a' && slug.[0] <= 'z' then slug
        else "w-" ^ slug
      in
      if String.length slug > 63 then String.sub slug 0 63 else slug
    in
    if valid_machine_name candidate then candidate else "workspace"
  end

let receive_exact carrier length =
  match carrier.receive () with
  | Some message when String.length message = length -> message
  | _ -> raise Refused

let noise_result = function Ok value -> value | Error _ -> raise Refused

(* Home side: proves home identity, verifies worker identity, calls
   [authenticate] with the proven key and optional join secret, sends
   the welcome name. Returns machine, worker key, ciphers. *)
let accept_handshake carrier ~(identity : identity) ~authenticate ?static ?ephemeral
    ?rekey_interval () =
  let static =
    match static with
    | Some pair -> pair
    | None -> (match x25519_generate () with Some pair -> pair | None -> raise Refused)
  in
  let noise =
    noise_result
      (Noise.handshake_create ~initiator:false ~prologue ~static ?ephemeral ())
  in
  ignore (noise_result (Noise.read noise (receive_exact carrier 32)));
  let hash = match Noise.hash noise with Some h -> h | None -> raise Refused in
  let signature =
    match identity_sign identity (home_label ^ static.public_key ^ hash) with
    | Some signature when String.length signature = 64 -> signature
    | _ -> raise Refused
  in
  carrier.send
    (noise_result (Noise.write noise (identity.public_key ^ signature)));
  let h2 = match Noise.hash noise with Some h -> h | None -> raise Refused in
  let payload = noise_result (Noise.read noise (receive_exact carrier 193)) in
  if String.length payload <> 32 + 64 + 1 + 32 then raise Refused;
  let key = String.sub payload 0 32 in
  let remote_static =
    match Noise.remote_static noise with Some s -> s | None -> raise Refused
  in
  if
    not
      (identity_verify ~public_key:key
         (machine_label ^ remote_static ^ h2)
         (String.sub payload 32 64))
  then raise Refused;
  let flag = Char.code payload.[96] in
  let secret = String.sub payload 97 32 in
  if flag > 1 || (flag = 0 && secret <> String.make 32 '\000') then
    raise Refused;
  let machine =
    match authenticate ~key ~has_secret:(flag = 1) ~secret with
    | Some machine -> machine
    | None -> raise Refused
  in
  let transport = noise_result (Noise.split noise) in
  let ciphers = make_ciphers ?interval:rekey_interval transport in
  (match cipher_encrypt ciphers (welcome_name machine) with
   | Ok welcome -> carrier.send welcome
   | Error _ -> raise Refused);
  (machine, key, ciphers)

(* Worker side: verifies the home key before proving its own and
   sending the join secret (link.ts dial). *)
let dial_handshake carrier ~home ~(identity : identity) ?secret ?static ?ephemeral
    ?rekey_interval () =
  let secret_bytes = match secret with Some s -> s | None -> String.make 32 '\000' in
  if String.length home <> 32 || String.length secret_bytes <> 32 then
    raise Refused;
  let static =
    match static with
    | Some pair -> pair
    | None -> (match x25519_generate () with Some pair -> pair | None -> raise Refused)
  in
  let noise =
    noise_result
      (Noise.handshake_create ~initiator:true ~prologue ~static ?ephemeral ())
  in
  carrier.send (noise_result (Noise.write noise ""));
  let h1 = match Noise.hash noise with Some h -> h | None -> raise Refused in
  let payload = noise_result (Noise.read noise (receive_exact carrier 192)) in
  if String.length payload <> 32 + 64 then raise Refused;
  let remote_static =
    match Noise.remote_static noise with Some s -> s | None -> raise Refused
  in
  if
    (not (constant_time_equal (String.sub payload 0 32) home))
    || not
         (identity_verify ~public_key:home
            (home_label ^ remote_static ^ h1)
            (String.sub payload 32 64))
  then raise Refused;
  let hash = match Noise.hash noise with Some h -> h | None -> raise Refused in
  let signature =
    match identity_sign identity (machine_label ^ static.public_key ^ hash) with
    | Some signature when String.length signature = 64 -> signature
    | _ -> raise Refused
  in
  let flag = if secret = None then "\000" else "\001" in
  carrier.send
    (noise_result
       (Noise.write noise (identity.public_key ^ signature ^ flag ^ secret_bytes)));
  let transport = noise_result (Noise.split noise) in
  let ciphers = make_ciphers ?interval:rekey_interval transport in
  let welcome =
    match carrier.receive () with
    | None -> raise Refused
    | Some ciphertext -> (
        match cipher_decrypt ciphers ciphertext with
        | Ok welcome -> welcome
        | Error _ -> raise Refused)
  in
  if not (valid_machine_name welcome) then raise Refused;
  (welcome, ciphers)

(* --- hello (wire.ts) --- *)

type hello = {
  protocol : int;
  os : string;
  arch : string;
  home : string;
  shell : string option;
  instance : string;
  version : string option;
  capabilities : string list;
  raw : Json.t;
}

type refusal =
  | Protocol_mismatch of { worker : int; server : int }
  | Protocol_error

let refusal_json = function
  | Protocol_mismatch { worker; server } ->
      Json.Object
        [
          ("type", Json.String "protocol-mismatch");
          ("worker", Json.Number (string_of_int worker));
          ("server", Json.Number (string_of_int server));
        ]
  | Protocol_error -> Json.Object [ ("type", Json.String "protocol-error") ]

let describe_refusal = function
  | Protocol_error ->
      "worker sent a first message this server can't read; update \
       opencode-worker on that machine"
  | Protocol_mismatch { worker; server } ->
      let update =
        if worker < server then "update opencode-worker on that machine"
        else "update OpenCode on this server"
      in
      Printf.sprintf "worker speaks protocol %d, this server needs %d; %s"
        worker server update

let string_field json name =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

let valid_hello_home home =
  let len = String.length home in
  (len > 0 && home.[0] = '/')
  || (len >= 3
      && ((home.[0] >= 'a' && home.[0] <= 'z')
          || (home.[0] >= 'A' && home.[0] <= 'Z'))
      && home.[1] = ':' && (home.[2] = '\\' || home.[2] = '/'))
  || (len >= 2 && home.[0] = '\\' && home.[1] = '\\')

let parse_hello bytes =
  match Json.parse bytes with
  | Error _ -> Error Protocol_error
  | Ok json -> (
      match (string_field json "type", Json.find "protocol" json) with
      | Some "hello", Some protocol_json -> (
          match Json.as_int protocol_json with
          | None -> Error Protocol_error
          | Some protocol ->
              if protocol < protocol_min || protocol > protocol_max then
                Error
                  (Protocol_mismatch { worker = protocol; server = protocol_max })
              else
                match
                  ( string_field json "os",
                    string_field json "arch",
                    string_field json "home",
                    string_field json "instance",
                    Json.find "processes" json )
                with
                | Some os, Some arch, Some home, Some instance,
                  Some (Json.Array _) when valid_hello_home home ->
                    Ok
                      {
                        protocol;
                        os;
                        arch;
                        home;
                        shell = string_field json "shell";
                        instance;
                        version = string_field json "version";
                        capabilities =
                          (match Json.find "capabilities" json with
                           | Some (Json.Array items) ->
                               List.filter_map
                                 (function Json.String s -> Some s | _ -> None)
                                 items
                           | _ -> []);
                        raw = json;
                      }
                | _ -> Error Protocol_error)
      | _ -> Error Protocol_error)

let hello_json ~protocol ~os ~arch ~home ?shell ~instance ?version
    ?(capabilities = []) () =
  Json.Object
    ([
       ("type", Json.String "hello");
       ("protocol", Json.Number (string_of_int protocol));
       ("os", Json.String os);
       ("arch", Json.String arch);
       ("home", Json.String home);
     ]
    @ (match shell with Some shell -> [ ("shell", Json.String shell) ] | None -> [])
    @ [
        ("instance", Json.String instance);
        ("processes", Json.Array []);
      ]
    @ (match version with
       | Some version -> [ ("version", Json.String version) ]
       | None -> [])
    @
    if capabilities = [] then []
    else
      [
        ( "capabilities",
          Json.Array (List.map (fun c -> Json.String c) capabilities) );
      ])

(* --- mux-v1 (mux.ts): binary channel multiplexer inside Noise
   transport messages, wire protocol 4. Header is 5 bytes: kind<<4 |
   flags, then channel_id u32 BE. Channel 0 link frames, channel 1
   pre-opened control JSON with MSG_END, dynamic >= 2 (odd home,
   even worker) bulk-read/bulk-write with receiver credits. --- *)

module Mux = struct
  let header_len = 5
  let max_payload = max_frame - min_frame - header_len
  let control_channel = 1
  let max_control_message = 16 * 1024 * 1024
  let initial_control_credit = 256 * 1024
  let default_control_credit = 512 * 1024
  let default_bulk_credit = 4 * 1024 * 1024
  let per_channel_bulk_credit = 1024 * 1024
  let relayed_bulk_credit = 256 * 1024
  let relayed_per_channel_bulk_credit = 128 * 1024
  let relayed_bulk_payload = 16 * 1024
  let min_channel_window = 64 * 1024
  let max_concurrent_channels = 256
  let reset_tombstone_cap = 512
  let max_window = 0xffff_ffff
  let max_reason_bytes = 512

  module Kind = struct
    let settings = 1
    let open_ = 2
    let open_ack = 3
    let data = 4
    let window_update = 5
    let reset = 6
    let go_away = 7
  end

  module Flag = struct
    let fin = 0x01
    let msg_end = 0x02
  end

  module Reset_code = struct
    let cancel = 0
    let protocol_error = 1
    let flow_control = 2
    let unsupported = 3
    let io_error = 4
    let denied = 5
    let superseded = 6
  end

  type budgets = { control : int; pty : int; mcp : int; bulk : int }

  let default_budgets =
    {
      control = default_control_credit;
      pty = 512 * 1024;
      mcp = 2 * 1024 * 1024;
      bulk = default_bulk_credit;
    }

  let workerd_budgets =
    {
      control = initial_control_credit;
      pty = 256 * 1024;
      mcp = 1024 * 1024;
      bulk = 2 * 1024 * 1024;
    }

  type settings = {
    control_credit : int;
    max_bulk_payload : int option;
    channels : string list;
  }

  type open_payload =
    | Bulk_read of {
        path : string;
        range : (int * int) option;
        initial_credit : int;
      }
    | Bulk_write of { path : string; mode : string; initial_credit : int }

  let open_kind = function Bulk_read _ -> "bulk-read" | Bulk_write _ -> "bulk-write"

  let open_initial_credit = function
    | Bulk_read { initial_credit; _ } -> initial_credit
    | Bulk_write { initial_credit; _ } -> initial_credit

  type fs_error_json = Json.t

  type open_ack =
    | Ack_ok of { initial_credit : int; info : Json.t option }
    | Ack_error of { code : int; message : string; fs_error : Json.t option }

  type frame =
    | Settings of settings
    | Open of int * open_payload
    | Open_ack of int * open_ack
    | Data of { channel : int; fin : bool; msg_end : bool; payload : string }
    | Window_update of int * int
    | Reset of int * int * string option
    | Go_away of int * int * string option

  type frame_error = Bad_frame | Too_long | Flow_control

  exception Channel_error of { code : int; message : string; fs_error : Json.t option }

  let channel_error code message = Channel_error { code; message; fs_error = None }

  let is_uint32 v = v >= 0 && v <= max_window
  let is_reset_code v = v >= 0 && v <= 6

  let settings_json settings =
    Json.Object
      ([
         ("version", Json.Number "1");
         ("controlCredit", Json.Number (string_of_int settings.control_credit));
       ]
      @ (match settings.max_bulk_payload with
         | Some value -> [ ("maxBulkPayload", Json.Number (string_of_int value)) ]
         | None -> [])
      @ [
          ( "channels",
            Json.Array (List.map (fun c -> Json.String c) settings.channels) );
        ])

  let open_json = function
    | Bulk_read { path; range; initial_credit } ->
        Json.Object
          ([
             ("kind", Json.String "bulk-read");
             ("path", Json.String path);
           ]
          @ (match range with
             | Some (offset, length) ->
                 [
                   ( "range",
                     Json.Object
                       [
                         ("offset", Json.Number (string_of_int offset));
                         ("length", Json.Number (string_of_int length));
                       ] );
                 ]
             | None -> [])
          @ [ ("initialCredit", Json.Number (string_of_int initial_credit)) ])
    | Bulk_write { path; mode; initial_credit } ->
        Json.Object
          [
            ("kind", Json.String "bulk-write");
            ("path", Json.String path);
            ("mode", Json.String mode);
            ("initialCredit", Json.Number (string_of_int initial_credit));
          ]

  let ack_json = function
    | Ack_ok { initial_credit; info } ->
        Json.Object
          ([
             ("ok", Json.Bool true);
             ("initialCredit", Json.Number (string_of_int initial_credit));
           ]
          @ (match info with Some info -> [ ("info", info) ] | None -> []))
    | Ack_error { code; message; fs_error } ->
        Json.Object
          ([
             ("ok", Json.Bool false);
             ("code", Json.Number (string_of_int code));
             ("message", Json.String message);
           ]
          @ (match fs_error with
             | Some error -> [ ("fsError", error) ]
             | None -> []))

  let int_field json name =
    match Json.find name json with Some value -> Json.as_int value | None -> None

  let parse_settings json =
    match
      ( int_field json "version",
        int_field json "controlCredit",
        Json.find "channels" json )
    with
    | Some 1, Some credit, Some (Json.Array channels)
      when credit >= initial_control_credit && credit <= max_window ->
        let channels =
          List.filter_map (function Json.String s -> Some s | _ -> None) channels
        in
        if List.length channels <> List.length (match Json.find "channels" json with Some (Json.Array l) -> l | _ -> [])
        then None
        else
          let max_bulk_payload = int_field json "maxBulkPayload" in
          (match max_bulk_payload with
           | Some value when value < 1024 || value > max_payload -> None
           | _ -> Some { control_credit = credit; max_bulk_payload; channels })
    | _ -> None

  let parse_open json =
    match (string_field json "kind", string_field json "path", int_field json "initialCredit") with
    | Some "bulk-read", Some path, Some credit when is_uint32 credit ->
        let range =
          match Json.find "range" json with
          | None -> Some None
          | Some range -> (
              match (int_field range "offset", int_field range "length") with
              | Some offset, Some length when offset >= 0 && length >= 0 ->
                  Some (Some (offset, length))
              | _ -> None)
        in
        (match range with
         | Some range -> Some (Bulk_read { path; range; initial_credit = credit })
         | None -> None)
    | Some "bulk-write", Some path, Some credit when is_uint32 credit -> (
        match string_field json "mode" with
        | Some (("write" | "append") as mode) ->
            Some (Bulk_write { path; mode; initial_credit = credit })
        | _ -> None)
    | _ -> None

  let parse_ack json =
    match Json.find "ok" json with
    | Some (Json.Bool true) -> (
        match int_field json "initialCredit" with
        | Some credit when is_uint32 credit ->
            Some (Ack_ok { initial_credit = credit; info = Json.find "info" json })
        | _ -> None)
    | Some (Json.Bool false) -> (
        match (int_field json "code", string_field json "message") with
        | Some code, Some message when is_reset_code code ->
            Some (Ack_error { code; message; fs_error = Json.find "fsError" json })
        | _ -> None)
    | _ -> None

  let pack kind flags channel payload =
    if not (is_uint32 channel) then Error Bad_frame
    else if String.length payload > max_payload then Error Too_long
    else begin
      let out = Bytes.create (header_len + String.length payload) in
      Bytes.set out 0 (Char.chr (((kind land 0x0f) lsl 4) lor (flags land 0x0f)));
      for i = 0 to 3 do
        Bytes.set out (1 + i)
          (Char.chr ((channel lsr ((3 - i) * 8)) land 0xff))
      done;
      Bytes.blit_string payload 0 out header_len (String.length payload);
      Ok (Bytes.to_string out)
    end

  let truncate_reason = function
    | None -> None
    | Some "" -> None
    | Some reason ->
        if String.length reason <= max_reason_bytes then Some reason
        else begin
          let end_ = ref max_reason_bytes in
          while !end_ > 0 && Char.code reason.[!end_] land 0xc0 = 0x80 do
            decr end_
          done;
          Some (String.sub reason 0 !end_)
        end

  let encode_reason = function
    | None -> Ok ""
    | Some "" -> Ok ""
    | Some reason ->
        if String.length reason > max_reason_bytes then Error Too_long else Ok reason

  let is_mux_frame plaintext =
    String.length plaintext >= header_len
    &&
    let kind = Char.code plaintext.[0] lsr 4 in
    kind >= Kind.settings && kind <= Kind.go_away

  let continues plaintext =
    if String.length plaintext < header_len then true
    else
      let kind = Char.code plaintext.[0] lsr 4 in
      let flags = Char.code plaintext.[0] land 0x0f in
      let channel =
        (Char.code plaintext.[1] lsl 24)
        lor (Char.code plaintext.[2] lsl 16)
        lor (Char.code plaintext.[3] lsl 8)
        lor Char.code plaintext.[4]
      in
      kind = Kind.data && channel = control_channel && flags land Flag.msg_end = 0

  let encode_frame = function
    | Settings settings ->
        pack Kind.settings 0 0 (Json.to_string (settings_json settings))
    | Open (channel, open_) ->
        if channel < 2 then Error Bad_frame
        else pack Kind.open_ 0 channel (Json.to_string (open_json open_))
    | Open_ack (channel, ack) ->
        if channel < 2 then Error Bad_frame
        else pack Kind.open_ack 0 channel (Json.to_string (ack_json ack))
    | Data { channel; fin; msg_end; payload } ->
        if channel < 1 || (channel = control_channel && fin) then Error Bad_frame
        else
          pack Kind.data
            ((if fin then Flag.fin else 0) lor if msg_end then Flag.msg_end else 0)
            channel payload
    | Window_update (channel, increment) ->
        if channel < 1 || not (is_uint32 increment) || increment = 0 then
          Error Bad_frame
        else begin
          let payload = Bytes.create 4 in
          for i = 0 to 3 do
            Bytes.set payload i
              (Char.chr ((increment lsr ((3 - i) * 8)) land 0xff))
          done;
          pack Kind.window_update 0 channel (Bytes.to_string payload)
        end
    | Reset (channel, code, reason) ->
        if channel < 2 || not (is_reset_code code) then Error Bad_frame
        else (
          match encode_reason reason with
          | Error _ as error -> error
          | Ok reason -> pack Kind.reset 0 channel (String.make 1 (Char.chr code) ^ reason))
    | Go_away (last, code, reason) ->
        if not (is_uint32 last) || not (is_reset_code code) then Error Bad_frame
        else (
          match encode_reason reason with
          | Error _ as error -> error
          | Ok reason ->
              let payload = Bytes.create (5 + String.length reason) in
              for i = 0 to 3 do
                Bytes.set payload i (Char.chr ((last lsr ((3 - i) * 8)) land 0xff))
              done;
              Bytes.set payload 4 (Char.chr code);
              Bytes.blit_string reason 0 payload 5 (String.length reason);
              pack Kind.go_away 0 0 (Bytes.to_string payload))

  let decode_frame plaintext =
    let length = String.length plaintext in
    if length < header_len || length > header_len + max_payload then Error Bad_frame
    else
      let kind = Char.code plaintext.[0] lsr 4 in
      let flags = Char.code plaintext.[0] land 0x0f in
      let channel =
        (Char.code plaintext.[1] lsl 24)
        lor (Char.code plaintext.[2] lsl 16)
        lor (Char.code plaintext.[3] lsl 8)
        lor Char.code plaintext.[4]
      in
      let payload = String.sub plaintext header_len (length - header_len) in
      let parse_json parse =
        match Json.parse payload with
        | Ok json -> (match parse json with Some value -> Ok value | None -> Error Bad_frame)
        | Error _ -> Error Bad_frame
      in
      if kind = Kind.settings then
        if flags <> 0 || channel <> 0 then Error Bad_frame
        else
          match parse_json parse_settings with
          | Ok settings -> Ok (Settings settings)
          | Error _ as error -> error
      else if kind = Kind.open_ then
        if flags <> 0 || channel < 2 then Error Bad_frame
        else
          match parse_json parse_open with
          | Ok open_ -> Ok (Open (channel, open_))
          | Error _ as error -> error
      else if kind = Kind.open_ack then
        if flags <> 0 || channel < 2 then Error Bad_frame
        else
          match parse_json parse_ack with
          | Ok ack -> Ok (Open_ack (channel, ack))
          | Error _ as error -> error
      else if kind = Kind.data then
        if channel < 1 || flags land lnot (Flag.fin lor Flag.msg_end) <> 0 then
          Error Bad_frame
        else
          let fin = flags land Flag.fin <> 0 in
          if channel = control_channel && fin then Error Bad_frame
          else
            Ok
              (Data
                 { channel; fin; msg_end = flags land Flag.msg_end <> 0; payload })
      else if kind = Kind.window_update then
        if flags <> 0 || channel < 1 || String.length payload <> 4 then
          Error Bad_frame
        else
          let increment =
            (Char.code payload.[0] lsl 24)
            lor (Char.code payload.[1] lsl 16)
            lor (Char.code payload.[2] lsl 8)
            lor Char.code payload.[3]
          in
          if increment = 0 then Error Bad_frame
          else Ok (Window_update (channel, increment))
      else if kind = Kind.reset then
        if
          flags <> 0 || channel < 2 || String.length payload < 1
          || String.length payload - 1 > max_reason_bytes
        then Error Bad_frame
        else
          let code = Char.code payload.[0] in
          if not (is_reset_code code) then Error Bad_frame
          else
            let reason =
              if String.length payload = 1 then None
              else Some (String.sub payload 1 (String.length payload - 1))
            in
            Ok (Reset (channel, code, reason))
      else if kind = Kind.go_away then
        if
          flags <> 0 || channel <> 0 || String.length payload < 5
          || String.length payload - 5 > max_reason_bytes
        then Error Bad_frame
        else
          let last =
            (Char.code payload.[0] lsl 24)
            lor (Char.code payload.[1] lsl 16)
            lor (Char.code payload.[2] lsl 8)
            lor Char.code payload.[3]
          in
          let code = Char.code payload.[4] in
          if not (is_reset_code code) then Error Bad_frame
          else
            let reason =
              if String.length payload = 5 then None
              else Some (String.sub payload 5 (String.length payload - 5))
            in
            Ok (Go_away (last, code, reason))
      else Error Bad_frame

  let encode_bulk_write_outcome = function
    | Ok () -> Json.to_string (Json.Object [ ("ok", Json.Bool true) ])
    | Error error ->
        Json.to_string
          (Json.Object [ ("ok", Json.Bool false); ("error", error) ])

  let decode_bulk_write_outcome text =
    match Json.parse text with
    | Ok json -> (
        match Json.find "ok" json with
        | Some (Json.Bool true) -> Some (Ok ())
        | Some (Json.Bool false) -> (
            match Json.find "error" json with
            | Some error -> Some (Error error)
            | None -> None)
        | _ -> None)
    | Error _ -> None

  type resumable_state = {
    cs : int;
    cr : int;
    cc : int;
    cw : int;
    nc : int;
    lr : int;
    mb : int;
    ps : bool;
  }

  type role = Home | Worker

  (* mux.ts ChannelClass: the local scheduling/budget class of a
     dynamic channel. Only bulk opens exist on the wire; pty, mcp and
     forward channels are opened locally with their class. *)
  type channel_class = Pty | Mcp | Forward | Bulk

  let channel_class_name = function
    | Pty -> "pty"
    | Mcp -> "mcp"
    | Forward -> "forward"
    | Bulk -> "bulk"

  let class_of_open _open = Bulk

  let quantum_of_class channel_class relayed =
    match channel_class with
    | Mcp -> 32 * 1024
    | Bulk -> if relayed then relayed_bulk_payload else max_payload
    | Pty | Forward -> 16 * 1024

  type channel = {
    channel_id : int;
    ack : open_ack;
    session : session;
    state : channel_state;
  }

  and channel_state = {
    cs_id : int;
    cs_class : channel_class;
    recv_window : int;
    mutable reserved : int;
    mutable send_credit : int;
    mutable send_window : int;
    mutable recv_credit : int;
    mutable consumed_since_update : int;
    mutable local_fin_queued : bool;
    mutable local_fin_sent : bool;
    mutable remote_fin : bool;
    mutable cs_closed : bool;
    mutable deficit : int;
    outbound : (string * int ref * bool) Queue.t;
    mutable outbound_bytes : int;
    inbound : string Queue.t;
    mutable inbound_error : exn option;
    mutable ack_result : (open_ack, exn) result option;
    mutable ack_waiting : bool;
  }

  and incoming = {
    incoming_id : int;
    incoming_open : open_payload;
    accept : initial_credit:int -> info:Json.t option -> channel option;
    reject : code:int -> message:string -> fs_error:Json.t option -> unit;
  }

  and session = {
    carrier : carrier;
    ciphers : ciphers;
    role : role;
    budgets : budgets;
    relayed : bool;
    supported : string list;
    on_control : string -> unit;
    on_open : (incoming -> unit) option;
    on_close : unit -> unit;
    on_state_change : (unit -> unit) option;
    mutex : Mutex.t;
    condition : Condition.t;
    mutable closed : bool;
    mutable peer_settings_received : bool;
    mutable peer_max_bulk_payload : int;
    mutable next_channel_id : int;
    mutable last_remote_channel_id : int;
    mutable peer_go_away : int option;
    mutable local_go_away : bool;
    mutable pty_available : int;
    mutable mcp_available : int;
    mutable bulk_available : int;
    mutable control_send_credit : int;
    mutable control_recv_credit : int;
    mutable control_consumed : int;
    control_window : int;
    control_outbound : (string * int ref * bool) Queue.t;
    mutable control_pending_in : string list;
    mutable control_pending_bytes : int;
    tier0 : frame Queue.t;
    channels : (int, channel_state) Hashtbl.t;
    pending_incoming : (int, unit) Hashtbl.t;
    mutable tier2_order : int list;
    mutable tier3_order : int list;
    tombstones : (int, unit) Hashtbl.t;
    mutable tombstone_order : int list;
    mutable listeners : (int -> unit) list;
  }

  let notify session = Condition.broadcast session.condition

  let record_tombstone session id =
    if not (Hashtbl.mem session.tombstones id) then begin
      Hashtbl.replace session.tombstones id ();
      session.tombstone_order <- session.tombstone_order @ [ id ];
      if List.length session.tombstone_order > reset_tombstone_cap then
        match session.tombstone_order with
        | oldest :: rest ->
            Hashtbl.remove session.tombstones oldest;
            session.tombstone_order <- rest
        | [] -> ()
    end

  let is_closed_channel session id =
    if Hashtbl.mem session.tombstones id then true
    else if id < 2 || Hashtbl.mem session.channels id || Hashtbl.mem session.pending_incoming id
    then false
    else if (id mod 2 = 1) = (session.role = Home) then id < session.next_channel_id
    else id <= session.last_remote_channel_id

  let notify_busy session =
    let open_count = Hashtbl.length session.channels in
    List.iter (fun listener -> try listener open_count with _ -> ()) session.listeners

  let enqueue_tier0 session frame =
    if not session.closed then begin
      Queue.add frame session.tier0;
      notify session
    end

  (* mux.ts budgetKey: forward channels draw on the bulk budget. *)
  let budget_available session = function
    | Pty -> session.pty_available
    | Mcp -> session.mcp_available
    | Forward | Bulk -> session.bulk_available

  let budget_add session channel_class delta =
    match channel_class with
    | Pty -> session.pty_available <- session.pty_available + delta
    | Mcp -> session.mcp_available <- session.mcp_available + delta
    | Forward | Bulk ->
        session.bulk_available <- session.bulk_available + delta

  let return_budget session ch =
    if ch.reserved <> 0 then begin
      budget_add session ch.cs_class ch.reserved;
      ch.reserved <- 0;
      notify session
    end

  let release_channel session ch error =
    if not ch.cs_closed then begin
      ch.cs_closed <- true;
      record_tombstone session ch.cs_id;
      Hashtbl.remove session.channels ch.cs_id;
      session.tier2_order <-
        List.filter (fun id -> id <> ch.cs_id) session.tier2_order;
      session.tier3_order <-
        List.filter (fun id -> id <> ch.cs_id) session.tier3_order;
      return_budget session ch;
      Queue.clear ch.outbound;
      ch.outbound_bytes <- 0;
      (match error with
       | Some exn ->
           if ch.inbound_error = None then ch.inbound_error <- Some exn;
           if ch.ack_waiting && ch.ack_result = None then
             ch.ack_result <- Some (Error exn)
       | None -> ());
      notify session;
      notify_busy session
    end

  let maybe_finalize session ch =
    if ch.local_fin_sent && ch.remote_fin then release_channel session ch None

  let close_session session =
    Mutex.lock session.mutex;
    let was_closed = session.closed in
    if not was_closed then begin
      session.closed <- true;
      let error = channel_error Reset_code.cancel "Link closed" in
      Hashtbl.iter (fun _ ch -> release_channel session ch (Some error)) session.channels;
      notify session
    end;
    Mutex.unlock session.mutex;
    if not was_closed then (try session.on_close () with _ -> ())

  let send_control_window session =
    if session.closed || session.control_consumed = 0 then ()
    else if
      session.control_consumed < session.control_window / 2
      && session.control_recv_credit >= max_payload
    then ()
    else begin
      let increment = session.control_consumed in
      session.control_consumed <- 0;
      session.control_recv_credit <- session.control_recv_credit + increment;
      enqueue_tier0 session (Window_update (control_channel, increment))
    end

  let send_channel_window session ch consumed =
    if ch.cs_closed || ch.remote_fin || consumed <= 0 || ch.recv_window = 0 then ()
    else begin
      ch.consumed_since_update <- ch.consumed_since_update + consumed;
      if ch.consumed_since_update >= ch.recv_window / 2 then begin
        let increment = ch.consumed_since_update in
        ch.consumed_since_update <- 0;
        ch.recv_credit <- ch.recv_credit + increment;
        enqueue_tier0 session (Window_update (ch.cs_id, increment))
      end
    end

  let per_channel_cap session channel_class requested =
    match channel_class with
    | Bulk | Forward ->
        min requested
          (if session.relayed then relayed_per_channel_bulk_credit
           else
             min per_channel_bulk_credit
               (max min_channel_window (session.budgets.bulk / 2)))
    | Pty | Mcp -> requested

  (* Caller holds session.mutex; waits release it via Condition. *)
  let reserve_budget session channel_class requested =
    let requested = per_channel_cap session channel_class requested in
    let min_required =
      if requested > 0 then min requested min_channel_window else 0
    in
    let rec wait () =
      if session.closed then
        raise (channel_error Reset_code.cancel "Link closed")
      else if session.peer_go_away <> None || session.local_go_away then
        raise (channel_error Reset_code.superseded "Link superseded")
      else if requested = 0 then 0
      else if budget_available session channel_class >= min_required then begin
        let take = min requested (budget_available session channel_class) in
        budget_add session channel_class (-take);
        take
      end
      else begin
        Condition.wait session.condition session.mutex;
        wait ()
      end
    in
    wait ()

  let make_channel session ch ack = { channel_id = ch.cs_id; ack; session; state = ch }

  let channel_send channel ?(msg_end = false) bytes =
    let session = channel.session and ch = channel.state in
    Mutex.lock session.mutex;
    let result =
      try
        if ch.cs_closed || ch.local_fin_queued then
          raise (channel_error Reset_code.cancel "Channel closed for writing");
        if bytes <> "" || msg_end then begin
          Queue.add (bytes, ref 0, msg_end) ch.outbound;
          ch.outbound_bytes <- ch.outbound_bytes + String.length bytes;
          notify session;
          let high_water = max ch.send_window (256 * 1024) in
          while ch.outbound_bytes >= high_water && not ch.cs_closed do
            Condition.wait session.condition session.mutex
          done;
          if ch.cs_closed && ch.outbound_bytes >= high_water then
            raise (channel_error Reset_code.cancel "Channel closed")
        end;
        Ok ()
      with exn -> Error exn
    in
    Mutex.unlock session.mutex;
    match result with Ok () -> () | Error exn -> raise exn

  let channel_finish channel =
    let session = channel.session and ch = channel.state in
    Mutex.lock session.mutex;
    let result =
      try
        if not ch.local_fin_sent then begin
          if ch.cs_closed then
            raise (channel_error Reset_code.cancel "Channel closed before finish");
          ch.local_fin_queued <- true;
          notify session;
          while not ch.local_fin_sent && not ch.cs_closed do
            Condition.wait session.condition session.mutex
          done;
          if not ch.local_fin_sent then
            raise (channel_error Reset_code.cancel "Channel closed before finish")
        end;
        Ok ()
      with exn -> Error exn
    in
    Mutex.unlock session.mutex;
    match result with Ok () -> () | Error exn -> raise exn

  let channel_reset channel code reason =
    let session = channel.session and ch = channel.state in
    Mutex.lock session.mutex;
    if not ch.cs_closed then begin
      let reason = truncate_reason reason in
      record_tombstone session ch.cs_id;
      enqueue_tier0 session (Reset (ch.cs_id, code, reason));
      release_channel session ch
        (Some
           (channel_error code
              (match reason with Some reason -> reason | None -> "Channel reset")))
    end;
    Mutex.unlock session.mutex

  (* Next inbound chunk, None at remote FIN; raises Channel_error. *)
  let channel_receive channel =
    let session = channel.session and ch = channel.state in
    Mutex.lock session.mutex;
    let rec wait () =
      if not (Queue.is_empty ch.inbound) then begin
        let chunk = Queue.take ch.inbound in
        send_channel_window session ch (String.length chunk);
        Some chunk
      end
      else if ch.remote_fin then None
      else
        match ch.inbound_error with
        | Some exn -> raise exn
        | None ->
            Condition.wait session.condition session.mutex;
            wait ()
    in
    let result = try Ok (wait ()) with exn -> Error exn in
    Mutex.unlock session.mutex;
    match result with Ok value -> value | Error exn -> raise exn

  let channel_collect channel =
    let buf = Buffer.create 65536 in
    let rec go () =
      match channel_receive channel with
      | Some chunk ->
          Buffer.add_string buf chunk;
          go ()
      | None -> Buffer.contents buf
    in
    go ()

  let pick_frame session =
    if not (Queue.is_empty session.tier0) then Some (Queue.take session.tier0)
    else if
      (not (Queue.is_empty session.control_outbound))
      && session.control_send_credit > 0
    then begin
      let bytes, offset, msg_end = Queue.peek session.control_outbound in
      let remaining = String.length bytes - !offset in
      let take = min remaining (min max_payload session.control_send_credit) in
      let slice = String.sub bytes !offset take in
      offset := !offset + take;
      session.control_send_credit <- session.control_send_credit - take;
      let done_ = !offset >= String.length bytes in
      if done_ then ignore (Queue.take session.control_outbound);
      Some
        (Data
           {
             channel = control_channel;
             fin = false;
             msg_end = done_ && msg_end;
             payload = slice;
           })
    end
    else begin
      (* Tier 2: interactive pty channels (round-robin); tier 3:
         weighted DRR across mcp, forward and bulk (mux.ts
         pickNextFrame/takeDynamicFrame). *)
      let take_dynamic get_order set_order max_chunk_cap =
        let count = List.length (get_order ()) in
        let rec visit visited =
          if visited >= count then None
          else
            match get_order () with
            | [] -> None
            | id :: rest ->
                set_order (rest @ [ id ]);
              (match Hashtbl.find_opt session.channels id with
               | None -> visit (visited + 1)
               | Some ch ->
                   if ch.cs_closed then visit (visited + 1)
                   else if Queue.is_empty ch.outbound then
                     if ch.local_fin_queued && not ch.local_fin_sent then begin
                       ch.local_fin_sent <- true;
                       notify session;
                       maybe_finalize session ch;
                       Some
                         (Data { channel = id; fin = true; msg_end = false; payload = "" })
                     end
                     else begin
                       ch.deficit <- 0;
                       visit (visited + 1)
                     end
                   else if ch.send_credit = 0 then visit (visited + 1)
                   else begin
                     let quantum =
                       quantum_of_class ch.cs_class session.relayed
                     in
                     if ch.deficit <= 0 then ch.deficit <- ch.deficit + quantum;
                     let bytes, offset, msg_end = Queue.peek ch.outbound in
                     let remaining = String.length bytes - !offset in
                     let cap =
                       min remaining
                         (min (min max_payload max_chunk_cap)
                            (min ch.send_credit (max ch.deficit 1)))
                     in
                     let slice = String.sub bytes !offset cap in
                     offset := !offset + cap;
                     ch.outbound_bytes <- ch.outbound_bytes - cap;
                     ch.send_credit <- ch.send_credit - cap;
                     ch.deficit <- max 0 (ch.deficit - cap);
                     let piece_done = !offset >= String.length bytes in
                     if piece_done then ignore (Queue.take ch.outbound);
                     let send_fin =
                       Queue.is_empty ch.outbound && ch.local_fin_queued
                       && not ch.local_fin_sent
                     in
                     if send_fin then ch.local_fin_sent <- true;
                     notify session;
                     if send_fin then maybe_finalize session ch;
                     Some
                       (Data
                          {
                            channel = id;
                            fin = send_fin;
                            msg_end = piece_done && msg_end;
                            payload = slice;
                          })
                   end)
        in
        visit 0
      in
      match
        take_dynamic
          (fun () -> session.tier2_order)
          (fun order -> session.tier2_order <- order)
          max_payload
      with
      | Some frame -> Some frame
      | None ->
          take_dynamic
            (fun () -> session.tier3_order)
            (fun order -> session.tier3_order <- order)
            session.peer_max_bulk_payload
    end

  let writer_loop session =
    let rec go () =
      Mutex.lock session.mutex;
      let frame =
        let rec wait () =
          match pick_frame session with
          | Some frame -> Some frame
          | None ->
              if session.closed then None
              else begin
                Condition.wait session.condition session.mutex;
                wait ()
              end
        in
        wait ()
      in
      Mutex.unlock session.mutex;
      match frame with
      | None -> ()
      | Some frame -> (
          match encode_frame frame with
          | Error _ -> close_session session
          | Ok plaintext -> (
              Mutex.lock session.ciphers.send_mutex;
              let sent =
                try
                  match cipher_encrypt session.ciphers plaintext with
                  | Ok ciphertext ->
                      session.carrier.send ciphertext;
                      true
                  | Error _ -> false
                with _ -> false
              in
              Mutex.unlock session.ciphers.send_mutex;
              if sent then begin
                (match session.on_state_change with
                 | Some hook -> (try hook () with _ -> ())
                 | None -> ());
                go ()
              end
              else close_session session))
    in
    go ()

  let handle_frame session frame =
    Mutex.lock session.mutex;
    let result =
      try
        (match frame with
         | Settings settings ->
             (match settings.max_bulk_payload with
              | Some value -> session.peer_max_bulk_payload <- value
              | None -> ());
             if not session.peer_settings_received then begin
               session.peer_settings_received <- true;
               let delta = settings.control_credit - initial_control_credit in
               if delta > 0 then begin
                 if session.control_send_credit + delta > max_window then
                   raise Refused;
                 session.control_send_credit <-
                   session.control_send_credit + delta;
                 notify session
               end
             end
         | Window_update (channel, increment) ->
             if channel = control_channel then begin
               if session.control_send_credit + increment > max_window then
                 raise Refused;
               session.control_send_credit <-
                 session.control_send_credit + increment;
               notify session
             end
             else if is_closed_channel session channel then ()
             else (
               match Hashtbl.find_opt session.channels channel with
               | None -> raise Refused
               | Some ch ->
                   if ch.send_credit + increment > max_window then raise Refused;
                   ch.send_credit <- ch.send_credit + increment;
                   if ch.send_credit > ch.send_window then
                     ch.send_window <- ch.send_credit;
                   notify session)
         | Open (channel, open_) ->
             let expected_even = session.role = Home in
             if
               (channel mod 2 = 0) <> expected_even
               || channel <= session.last_remote_channel_id
             then raise Refused;
             session.last_remote_channel_id <- channel;
             if session.local_go_away then begin
               record_tombstone session channel;
               enqueue_tier0 session
                 (Open_ack
                    ( channel,
                      Ack_error
                        {
                          code = Reset_code.superseded;
                          message = "Link draining";
                          fs_error = None;
                        } ))
             end
             else if
               Hashtbl.length session.channels
               + Hashtbl.length session.pending_incoming
               >= max_concurrent_channels
             then begin
               record_tombstone session channel;
               enqueue_tier0 session
                 (Open_ack
                    ( channel,
                      Ack_error
                        {
                          code = Reset_code.flow_control;
                          message = "Too many concurrent channels";
                          fs_error = None;
                        } ))
             end
             else if session.on_open = None then begin
               record_tombstone session channel;
               enqueue_tier0 session
                 (Open_ack
                    ( channel,
                      Ack_error
                        {
                          code = Reset_code.unsupported;
                          message =
                            "Unsupported channel kind: " ^ open_kind open_;
                          fs_error = None;
                        } ))
             end
             else begin
               Hashtbl.replace session.pending_incoming channel ();
               let settled = ref false in
               let incoming =
                 {
                   incoming_id = channel;
                   incoming_open = open_;
                   accept =
                     (fun ~initial_credit ~info ->
                       Mutex.lock session.mutex;
                       let result =
                         try
                           if
                             !settled || session.closed || session.local_go_away
                             || Hashtbl.mem session.tombstones channel
                           then None
                           else begin
                             settled := true;
                             let reserved =
                               reserve_budget session (class_of_open open_)
                                 initial_credit
                             in
                             Hashtbl.remove session.pending_incoming channel;
                             if
                               session.closed || session.local_go_away
                               || Hashtbl.mem session.tombstones channel
                             then begin
                               budget_add session (class_of_open open_)
                                 reserved;
                               notify session;
                               None
                             end
                             else begin
                               let ch =
                                 {
                                   cs_id = channel;
                                   cs_class = class_of_open open_;
                                   recv_window = reserved;
                                   reserved;
                                   send_credit = open_initial_credit open_;
                                   send_window = open_initial_credit open_;
                                   recv_credit = reserved;
                                   consumed_since_update = 0;
                                   local_fin_queued = false;
                                   local_fin_sent = false;
                                   remote_fin =
                                     (match open_ with
                                      | Bulk_read _ -> true
                                      | Bulk_write _ -> false);
                                   cs_closed = false;
                                   deficit = 0;
                                   outbound = Queue.create ();
                                   outbound_bytes = 0;
                                   inbound = Queue.create ();
                                   inbound_error = None;
                                   ack_result = None;
                                   ack_waiting = false;
                                 }
                               in
                               Hashtbl.replace session.channels channel ch;
                               (if class_of_open open_ = Pty then
                                  session.tier2_order <-
                                    session.tier2_order @ [ channel ]
                                else
                                  session.tier3_order <-
                                    session.tier3_order @ [ channel ]);
                               notify_busy session;
                               let ack =
                                 Ack_ok { initial_credit = reserved; info }
                               in
                               enqueue_tier0 session (Open_ack (channel, ack));
                               Some (make_channel session ch ack)
                             end
                           end
                         with _ -> None
                       in
                       Mutex.unlock session.mutex;
                       result);
                   reject =
                     (fun ~code ~message ~fs_error ->
                       Mutex.lock session.mutex;
                       if
                         (not !settled) && (not session.closed)
                         && not (Hashtbl.mem session.tombstones channel)
                       then begin
                         settled := true;
                         Hashtbl.remove session.pending_incoming channel;
                         record_tombstone session channel;
                         enqueue_tier0 session
                           (Open_ack
                              (channel, Ack_error { code; message; fs_error }))
                       end;
                       Mutex.unlock session.mutex);
                 }
               in
               let on_open = Option.get session.on_open in
               ignore
                 (Thread.create
                    (fun () ->
                      (try on_open incoming with _ -> ());
                      Mutex.lock session.mutex;
                      Hashtbl.remove session.pending_incoming channel;
                      Mutex.unlock session.mutex)
                    ())
             end
         | Open_ack (channel, ack) ->
             if is_closed_channel session channel then ()
             else (
               match Hashtbl.find_opt session.channels channel with
               | Some ch when ch.ack_waiting -> (
                   match ack with
                   | Ack_error { code; message; fs_error } ->
                       record_tombstone session channel;
                       release_channel session ch
                         (Some (Channel_error { code; message; fs_error }))
                   | Ack_ok { initial_credit; _ } ->
                       ch.send_credit <- initial_credit;
                       ch.send_window <- initial_credit;
                       ch.ack_result <- Some (Ok ack);
                       notify session)
               | _ -> raise Refused)
         | Data { channel; fin; msg_end; payload } ->
             if channel = control_channel then begin
               if String.length payload > session.control_recv_credit then
                 raise Refused;
               session.control_recv_credit <-
                 session.control_recv_credit - String.length payload;
               session.control_pending_bytes <-
                 session.control_pending_bytes + String.length payload;
               if session.control_pending_bytes > max_control_message then
                 raise Refused;
               session.control_pending_in <- payload :: session.control_pending_in;
               if msg_end then begin
                 let assembled =
                   String.concat "" (List.rev session.control_pending_in)
                 in
                 let bytes = session.control_pending_bytes in
                 session.control_pending_in <- [];
                 session.control_pending_bytes <- 0;
                 Mutex.unlock session.mutex;
                 (try session.on_control assembled with _ -> ());
                 Mutex.lock session.mutex;
                 session.control_consumed <- session.control_consumed + bytes;
                 send_control_window session
               end
               else begin
                 session.control_consumed <-
                   session.control_consumed + String.length payload;
                 send_control_window session
               end
             end
             else if is_closed_channel session channel then ()
             else (
               match Hashtbl.find_opt session.channels channel with
               | None -> raise Refused
               | Some ch ->
                   if ch.remote_fin then raise Refused;
                   if String.length payload > ch.recv_credit then raise Refused;
                   ch.recv_credit <- ch.recv_credit - String.length payload;
                   if payload <> "" then Queue.add payload ch.inbound;
                   if fin then begin
                     ch.remote_fin <- true;
                     return_budget session ch;
                     maybe_finalize session ch
                   end;
                   notify session)
         | Reset (channel, code, reason) ->
             if is_closed_channel session channel then ()
             else if Hashtbl.mem session.pending_incoming channel then begin
               Hashtbl.remove session.pending_incoming channel;
               record_tombstone session channel
             end
             else (
               match Hashtbl.find_opt session.channels channel with
               | None -> raise Refused
               | Some ch ->
                   record_tombstone session channel;
                   release_channel session ch
                     (Some
                        (channel_error code
                           (match reason with
                            | Some reason -> reason
                            | None ->
                                Printf.sprintf "Channel reset (%d)" code))))
         | Go_away (last, code, reason) ->
             session.peer_go_away <- Some last;
             let error =
               channel_error code
                 (match reason with
                  | Some reason -> reason
                  | None -> "Link going away")
             in
             let doomed =
               Hashtbl.fold
                 (fun _ ch acc ->
                   let local = (ch.cs_id mod 2 = 1) = (session.role = Home) in
                   if local && ch.cs_id > last then ch :: acc else acc)
                 session.channels []
             in
             List.iter
               (fun ch ->
                 record_tombstone session ch.cs_id;
                 release_channel session ch (Some error))
               doomed);
        Ok ()
      with exn -> Error exn
    in
    Mutex.unlock session.mutex;
    match result with Ok () -> () | Error exn -> raise exn

  let reader_loop session =
    let rec go () =
      match session.carrier.receive () with
      | None -> close_session session
      | Some ciphertext -> (
          Mutex.lock session.ciphers.receive_mutex;
          let plaintext = cipher_decrypt session.ciphers ciphertext in
          Mutex.unlock session.ciphers.receive_mutex;
          match plaintext with
          | Error _ -> close_session session
          | Ok plaintext -> (
              match decode_frame plaintext with
              | Error _ -> close_session session
              | Ok frame -> (
                  try
                    handle_frame session frame;
                    (match session.on_state_change with
                     | Some hook -> (try hook () with _ -> ())
                     | None -> ());
                    if session.closed then () else go ()
                  with _ -> close_session session)))
    in
    go ()

  let open_session carrier ciphers ~role ?(budgets = default_budgets)
      ?(relayed = false) ?(send_settings = true)
      ?(supported = [ "bulk-read"; "bulk-write" ]) ?initial_state ~on_control
      ?on_open ?(on_close = fun () -> ()) ?on_state_change () =
    let session =
      {
        carrier;
        ciphers;
        role;
        budgets;
        relayed;
        supported;
        on_control;
        on_open;
        on_close;
        on_state_change;
        mutex = Mutex.create ();
        condition = Condition.create ();
        closed = false;
        peer_settings_received =
          (match initial_state with Some state -> state.ps | None -> false);
        peer_max_bulk_payload =
          (match initial_state with
           | Some state -> state.mb
           | None -> if relayed then relayed_bulk_payload else max_payload);
        next_channel_id =
          (match initial_state with
           | Some state -> state.nc
           | None -> if role = Home then 3 else 2);
        last_remote_channel_id =
          (match initial_state with Some state -> state.lr | None -> 0);
        peer_go_away = None;
        local_go_away = false;
        pty_available = budgets.pty;
        mcp_available = budgets.mcp;
        bulk_available = budgets.bulk;
        control_send_credit =
          (match initial_state with
           | Some state -> state.cs
           | None -> initial_control_credit);
        control_recv_credit =
          (match initial_state with Some state -> state.cr | None -> budgets.control);
        control_consumed =
          (match initial_state with Some state -> state.cc | None -> 0);
        control_window =
          (match initial_state with Some state -> state.cw | None -> budgets.control);
        control_outbound = Queue.create ();
        control_pending_in = [];
        control_pending_bytes = 0;
        tier0 = Queue.create ();
        channels = Hashtbl.create 16;
        pending_incoming = Hashtbl.create 16;
        tier2_order = [];
        tier3_order = [];
        tombstones = Hashtbl.create 16;
        tombstone_order = [];
        listeners = [];
      }
    in
    if send_settings then
      enqueue_tier0 session
        (Settings
           {
             control_credit = budgets.control;
             max_bulk_payload =
               Some (if relayed then relayed_bulk_payload else max_payload);
             channels = supported;
           });
    ignore (Thread.create writer_loop session);
    ignore (Thread.create reader_loop session);
    session

  let send_control session message =
    if String.length message > max_control_message then raise Refused;
    Mutex.lock session.mutex;
    if not session.closed then begin
      Queue.add (message, ref 0, true) session.control_outbound;
      notify session
    end;
    Mutex.unlock session.mutex

  let open_channel session ?channel_class open_ =
    let channel_class =
      match channel_class with Some c -> c | None -> class_of_open open_
    in
    Mutex.lock session.mutex;
    let result =
      try
        if session.closed then
          raise (channel_error Reset_code.cancel "Link closed");
        if session.peer_go_away <> None || session.local_go_away then
          raise (channel_error Reset_code.superseded "Link superseded");
        if Hashtbl.length session.channels >= max_concurrent_channels then
          raise
            (channel_error Reset_code.flow_control "Too many open channels");
        if session.next_channel_id > max_window - 2 then
          raise
            (channel_error Reset_code.flow_control "Channel ID space exhausted");
        let reserved =
          reserve_budget session channel_class (open_initial_credit open_)
        in
        let open_with_budget =
          match open_ with
          | Bulk_read ({ path; range; _ }) ->
              Bulk_read { path; range; initial_credit = reserved }
          | Bulk_write { path; mode; _ } ->
              Bulk_write { path; mode; initial_credit = reserved }
        in
        let id = session.next_channel_id in
        (match encode_frame (Open (id, open_with_budget)) with
         | Error error ->
             budget_add session channel_class reserved;
             notify session;
             raise
               (channel_error Reset_code.protocol_error
                  (Printf.sprintf "Invalid OPEN frame: %s"
                     (match error with
                      | Bad_frame -> "BadFrame"
                      | Too_long -> "TooLong"
                      | Flow_control -> "FlowControl")))
         | Ok _ -> ());
        session.next_channel_id <- id + 2;
        let is_read = match open_ with Bulk_read _ -> true | Bulk_write _ -> false in
        let ch =
          {
            cs_id = id;
            cs_class = channel_class;
            recv_window = reserved;
            reserved;
            send_credit = 0;
            send_window = 0;
            recv_credit = reserved;
            consumed_since_update = 0;
            local_fin_queued = is_read;
            local_fin_sent = is_read;
            remote_fin = false;
            cs_closed = false;
            deficit = 0;
            outbound = Queue.create ();
            outbound_bytes = 0;
            inbound = Queue.create ();
            inbound_error = None;
            ack_result = None;
            ack_waiting = true;
          }
        in
        Hashtbl.replace session.channels id ch;
        (if channel_class = Pty then
           session.tier2_order <- session.tier2_order @ [ id ]
         else session.tier3_order <- session.tier3_order @ [ id ]);
        notify_busy session;
        enqueue_tier0 session (Open (id, open_with_budget));
        while ch.ack_result = None && not ch.cs_closed do
          Condition.wait session.condition session.mutex
        done;
        (match ch.ack_result with
         | Some (Ok ack) -> Ok (make_channel session ch ack)
         | Some (Error exn) -> raise exn
         | None ->
             raise
               (match ch.inbound_error with
                | Some exn -> exn
                | None -> channel_error Reset_code.cancel "Channel closed"))
      with exn -> Error exn
    in
    Mutex.unlock session.mutex;
    match result with Ok channel -> channel | Error exn -> raise exn

  let go_away session code reason =
    Mutex.lock session.mutex;
    session.local_go_away <- true;
    enqueue_tier0 session
      (Go_away (session.last_remote_channel_id, code, truncate_reason reason));
    notify session;
    Mutex.unlock session.mutex

  let snapshot session =
    Mutex.lock session.mutex;
    let result =
      if
        session.closed || session.local_go_away || session.peer_go_away <> None
        || Hashtbl.length session.channels > 0
        || Hashtbl.length session.pending_incoming > 0
        || (not (Queue.is_empty session.tier0))
        || (not (Queue.is_empty session.control_outbound))
        || session.control_pending_bytes > 0
      then None
      else
        Some
          {
            cs = session.control_send_credit;
            cr = session.control_recv_credit;
            cc = session.control_consumed;
            cw = session.control_window;
            nc = session.next_channel_id;
            lr = session.last_remote_channel_id;
            mb = session.peer_max_bulk_payload;
            ps = session.peer_settings_received;
          }
    in
    Mutex.unlock session.mutex;
    result

  let open_channels session = Hashtbl.length session.channels
  let bulk_budget session = session.budgets.bulk
  let channel_class channel = channel.state.cs_class

  let available_budget session channel_class =
    Mutex.lock session.mutex;
    let value = budget_available session channel_class in
    Mutex.unlock session.mutex;
    value
  let is_closed session = session.closed

  let on_channels_change session listener =
    Mutex.lock session.mutex;
    session.listeners <- listener :: session.listeners;
    Mutex.unlock session.mutex;
    fun () ->
      Mutex.lock session.mutex;
      session.listeners <-
        List.filter (fun other -> other != listener) session.listeners;
      Mutex.unlock session.mutex
end

(* --- registry (machines.ts) --- *)

type connection = {
  machine : string;
  key : string;
  hello : hello;
  carrier : carrier;
  ciphers : ciphers;
  mutable alive : bool;
  pending : (int, Json.t option ref * Condition.t) Hashtbl.t;
  pending_mutex : Mutex.t;
  mutable next_req : int;
  inbox : Json.t Queue.t;
  mutable mux : Mux.session option;
  mutable handler : (Json.t -> unit) option;
  (* Peer links up on this connection (driver.ts links). *)
  links : (string, unit) Hashtbl.t;
}

type machine_entry = {
  name : string;
  mutable key : string option;
  mutable invitation : (string * int * bool) option;
  (* secret hash (base64url sha256), expires ms, replace *)
  mutable connection : connection option;
  mutable refused : refusal option;
}

(* machines.ts RelayMode: whether this home's Iroh endpoint uses n0's
   public relays or custom relay servers. *)
type relay_mode = Public_relays | Custom_relays

type registry = {
  identity : identity;
  machines : (string, machine_entry) Hashtbl.t;
  mutex : Mutex.t;
  db : Sqlite_store.t option ref;
  drivers : (string, driver) Hashtbl.t;
  mutable relay_mode : relay_mode;
  (* machines.ts links/forwards: the peer link between a pair, and
     the forwards this home granted. *)
  peer_links : (string, string) Hashtbl.t;
  forwards : (string, string * string * string) Hashtbl.t;
  peer_mutex : Mutex.t;
  linking_mutex : Mutex.t;
}

and driver = {
  driver_registry : registry;
  driver_machine : string;
  processes : (string, driver_process) Hashtbl.t;
  driver_mutex : Mutex.t;
  mutable driver_connection : connection option;
  mutable driver_instance : string option;
  mutable on_output : (string -> string -> string -> unit) option;
  mutable on_lost : (string -> string -> unit) option;
}

and driver_process = {
  process_id : string;
  mutable pid : int option;
  mutable started_error : string option;
  mutable exit : Json.t option;
  mutable delivered : int;
  output : Buffer.t;
}

let make_registry identity =
  {
    identity;
    machines = Hashtbl.create 16;
    mutex = Mutex.create ();
    db = ref None;
    drivers = Hashtbl.create 4;
    relay_mode = Public_relays;
    peer_links = Hashtbl.create 8;
    forwards = Hashtbl.create 8;
    peer_mutex = Mutex.create ();
    linking_mutex = Mutex.create ();
  }

let configure_relays registry mode = registry.relay_mode <- mode

(* machines.ts relayPolicy: direct Iroh and WebSocket links stay
   unthrottled at 4 MiB chunks; n0 public relays use 64 KiB chunks and
   1 home-global bulk permit per direction; custom relays 256 KiB
   chunks and 4 permits. *)
let relay_policy ~relayed mode =
  if not relayed then (4 * 1024 * 1024, None)
  else
    match mode with
    | Custom_relays -> (256 * 1024, Some 4)
    | Public_relays -> (64 * 1024, Some 1)

let connection_relayed connection =
  match connection.carrier.describe with
  | None -> false
  | Some describe -> (
      match describe () with
      | Json.Object fields -> (
          match List.assoc_opt "type" fields with
          | Some (Json.String "iroh") -> (
              match List.assoc_opt "route" fields with
              | Some (Json.Object route) ->
                  List.assoc_opt "path" route = Some (Json.String "relayed")
              | _ -> false)
          | _ -> false)
      | _ -> false)

let transfer_chunk_bytes registry connection =
  fst
    (relay_policy ~relayed:(connection_relayed connection)
       registry.relay_mode)

let _registry_identity registry = registry.identity

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

(* --- persistence (machines.ts: machine rows + kv invitations) ---
   Known machines and their paired keys live in the [machine] table
   (key base64url, null until joined); a pending invitation lives in
   kv under [machine.invite:<id>] holding only the secret's hash, so
   a restart between printing a join string and receiving its worker
   still honours it. Live connections stay process-local. *)

let invite_prefix = "machine.invite:"

let persist registry script =
  match !(registry.db) with
  | None -> ()
  | Some db -> ignore (Sqlite_store.exec db script)

let persist_machine_row registry name =
  persist registry
    ("INSERT INTO machine (id, key, time_created) VALUES ("
    ^ String.concat ", "
        [
          Sqlite_store.sql_text name;
          "NULL";
          string_of_int (now_ms ());
        ]
    ^ ") ON CONFLICT(id) DO NOTHING;")

let persist_invitation registry name (hash, expires, replace) =
  let at = now_ms () in
  let value =
    Json.to_string
      (Json.Object
         [
           ("hash", Json.String hash);
           ("expires", Json.Number (string_of_int expires));
           ("replace", Json.Bool replace);
         ])
  in
  persist registry
    ("INSERT INTO kv (key, value, time_created, time_updated) VALUES ("
    ^ String.concat ", "
        [
          Sqlite_store.sql_text (invite_prefix ^ name);
          Sqlite_store.sql_text value;
          string_of_int at;
          string_of_int at;
        ]
    ^ ") ON CONFLICT(key) DO UPDATE SET value = excluded.value, \
       time_updated = excluded.time_updated;")

let persist_invitation_remove registry name =
  persist registry
    ("DELETE FROM kv WHERE key = "
    ^ Sqlite_store.sql_text (invite_prefix ^ name)
    ^ ";")

let persist_key registry name key =
  persist registry
    ("UPDATE machine SET key = "
    ^ Sqlite_store.sql_text (base64url_encode key)
    ^ " WHERE id = " ^ Sqlite_store.sql_text name ^ ";")

(* Load durable machines/keys/invitations; write-through starts for
   every later invite/join/remove. Corrupt invitation entries are
   ignored and expired ones forgotten, as in findInvitation. *)
let attach_db registry db =
  registry.db := Some db;
  Mutex.lock registry.mutex;
  (match Sqlite_store.query db [ "id"; "key" ] "FROM machine" with
   | Ok rows ->
       List.iter
         (function
           | [ Some name; key ] ->
               let key =
                 match key with
                 | Some encoded -> (
                     match base64url_decode encoded with
                     | Some raw when String.length raw = 32 -> Some raw
                     | _ -> None)
                 | None -> None
               in
               (match Hashtbl.find_opt registry.machines name with
                | Some entry -> if entry.key = None then entry.key <- key
                | None ->
                    Hashtbl.replace registry.machines name
                      {
                        name;
                        key;
                        invitation = None;
                        connection = None;
                        refused = None;
                      })
           | _ -> ())
         rows
   | Error _ -> ());
  (match
     Sqlite_store.query db [ "key"; "value" ]
       ("FROM kv WHERE key >= " ^ Sqlite_store.sql_text invite_prefix
       ^ " AND key < "
       ^ Sqlite_store.sql_text (invite_prefix ^ "\xff")
       ^ " ORDER BY key")
   with
   | Ok rows ->
       let now = now_ms () in
       List.iter
         (function
           | [ Some key; Some value ] -> (
               let name =
                 String.sub key (String.length invite_prefix)
                   (String.length key - String.length invite_prefix)
               in
               match Json.parse value with
               | Ok json -> (
                   match
                     ( (match Json.find "hash" json with
                        | Some (Json.String hash) -> Some hash
                        | _ -> None),
                       (match Json.find "expires" json with
                        | Some (Json.Number text) -> int_of_string_opt text
                        | _ -> None),
                       (match Json.find "replace" json with
                        | Some (Json.Bool replace) -> Some replace
                        | _ -> None) )
                   with
                   | Some hash, Some expires, Some replace ->
                       if expires <= now then
                         persist_invitation_remove registry name
                       else
                         (match Hashtbl.find_opt registry.machines name with
                          | Some entry ->
                              if entry.invitation = None then
                                entry.invitation <-
                                  Some (hash, expires, replace)
                          | None -> ())
                   | _ -> ())
               | Error _ -> ())
           | _ -> ())
         rows
   | Error _ -> ());
  Mutex.unlock registry.mutex

let registry_identity registry = registry.identity

let secret_digest secret = base64url_encode (sha256 secret)

type invite_error =
  | Invalid_name of string
  | Already_paired of string
  | Join_too_long of int

let invite registry ~name ~reach ~replace =
  if not (valid_machine_name name) then Error (Invalid_name name)
  else begin
    let expires = now_ms () + invite_ttl_ms in
    let length = Join.encoded_length ~reach ~expires in
    if length > Join.max_length then Error (Join_too_long length)
    else begin
      Mutex.lock registry.mutex;
      let entry =
        match Hashtbl.find_opt registry.machines name with
        | Some entry -> entry
        | None ->
            let entry =
              {
                name;
                key = None;
                invitation = None;
                connection = None;
                refused = None;
              }
            in
            Hashtbl.replace registry.machines name entry;
            entry
      in
      let result =
        if entry.key <> None && not replace then Error (Already_paired name)
        else begin
          let secret = random_bytes 32 in
          let invitation = (secret_digest secret, expires, replace) in
          entry.invitation <- Some invitation;
          persist_machine_row registry name;
          persist_invitation registry name invitation;
          Ok
            ( Join.encode
                {
                  Join.home = registry.identity.public_key;
                  secret;
                  expires;
                  reach;
                },
              expires )
        end
      in
      Mutex.unlock registry.mutex;
      result
    end
  end

let identify registry key =
  Mutex.lock registry.mutex;
  let found =
    Hashtbl.fold
      (fun name entry acc ->
        match (acc, entry.key) with
        | Some _, _ -> acc
        | None, Some paired when constant_time_equal paired key -> Some name
        | None, _ -> None)
      registry.machines None
  in
  Mutex.unlock registry.mutex;
  found

(* Spends the secret either way it matches an invitation; returns the
   machine paired with [key]. Only a 32-byte Ed25519 public key is
   ever stored, and the secret is not spent on a malformed call
   (machines.ts join). *)
let join registry ~secret ~key =
  if String.length key <> 32 then None
  else begin
    let digest = secret_digest secret in
    Mutex.lock registry.mutex;
    let now = now_ms () in
    let found = ref None in
    Hashtbl.iter
      (fun name entry ->
        match entry.invitation with
        | Some (hash, expires, replace) ->
            if expires <= now then begin
              entry.invitation <- None;
              persist_invitation_remove registry name
            end
            else if constant_time_equal hash digest && !found = None then begin
              (* Spent on the try, not on success. *)
              entry.invitation <- None;
              persist_invitation_remove registry name;
              let duplicate =
                Hashtbl.fold
                  (fun other other_entry acc ->
                    acc
                    || (other <> name
                       &&
                       match other_entry.key with
                       | Some paired -> constant_time_equal paired key
                       | None -> false))
                  registry.machines false
              in
              if (entry.key = None || replace) && not duplicate then begin
                entry.key <- Some key;
                persist_machine_row registry name;
                persist_key registry name key;
                found := Some name
              end
            end
        | None -> ())
      registry.machines;
    Mutex.unlock registry.mutex;
    !found
  end

let authenticate registry ~key ~has_secret ~secret =
  match identify registry key with
  | Some _ as machine -> machine
  | None -> if has_secret then join registry ~secret ~key else None

let remove registry name =
  Mutex.lock registry.mutex;
  let existed = Hashtbl.mem registry.machines name in
  (match Hashtbl.find_opt registry.machines name with
   | Some entry -> (
       match entry.connection with
       | Some connection -> connection.alive <- false
       | None -> ())
   | None -> ());
  Hashtbl.remove registry.machines name;
  Mutex.lock registry.peer_mutex;
  let dead_forwards =
    Hashtbl.fold
      (fun id (from, to_, _) acc ->
        if from = name || to_ = name then id :: acc else acc)
      registry.forwards []
  in
  List.iter (Hashtbl.remove registry.forwards) dead_forwards;
  let dead_links =
    Hashtbl.fold
      (fun pair _ acc ->
        if List.mem name (String.split_on_char ' ' pair) then pair :: acc
        else acc)
      registry.peer_links []
  in
  List.iter (Hashtbl.remove registry.peer_links) dead_links;
  Mutex.unlock registry.peer_mutex;
  if existed then begin
    persist registry
      ("DELETE FROM machine WHERE id = " ^ Sqlite_store.sql_text name ^ ";");
    persist_invitation_remove registry name
  end;
  Mutex.unlock registry.mutex;
  existed

let entry_of registry name =
  Mutex.lock registry.mutex;
  let entry = Hashtbl.find_opt registry.machines name in
  Mutex.unlock registry.mutex;
  entry

let is_online registry name =
  match entry_of registry name with
  | Some { connection = Some connection; _ } -> connection.alive
  | _ -> false

let is_paired registry name =
  match entry_of registry name with
  | Some { key = Some _; _ } -> true
  | _ -> false

let known registry name = entry_of registry name <> None

let status_json registry entry =
  match entry.connection with
  | Some connection when connection.alive ->
      Json.Object
        ([
           ("type", Json.String "online");
           ("os", Json.String connection.hello.os);
           ("arch", Json.String connection.hello.arch);
         ]
        @ (match connection.hello.version with
           | Some version -> [ ("version", Json.String version) ]
           | None -> [])
        @ [
            ( "connection",
              match connection.carrier.describe with
              | Some describe -> describe ()
              | None -> Json.Object [ ("type", Json.String "websocket") ] );
          ])
  | _ -> (
      match entry.refused with
      | Some refusal ->
          Json.Object
            [ ("type", Json.String "incompatible"); ("reason", refusal_json refusal) ]
      | None ->
          ignore registry;
          Json.Object
            [
              ( "type",
                Json.String (if entry.key <> None then "offline" else "unpaired") );
            ])

let list_json registry =
  Mutex.lock registry.mutex;
  let entries =
    Hashtbl.fold (fun _ entry acc -> entry :: acc) registry.machines []
    |> List.sort (fun a b -> String.compare a.name b.name)
  in
  let json =
    Json.Array
      (List.map
         (fun entry ->
           Json.Object
             [ ("id", Json.String entry.name); ("status", status_json registry entry) ])
         entries)
  in
  Mutex.unlock registry.mutex;
  json

let send_message connection json =
  match connection.mux with
  | Some mux -> Mux.send_control mux (Json.to_string json)
  | None -> write_frames connection.carrier connection.ciphers (Json.to_string json)

let dispatch_message connection json =
  (match (string_field json "type", string_field json "link") with
   | Some "peer-closed", Some link -> Hashtbl.remove connection.links link
   | _ -> ());
  let req =
    match Json.find "req" json with
    | Some value -> Json.as_int value
    | None -> None
  in
  Mutex.lock connection.pending_mutex;
  let waiter =
    match req with
    | Some req -> Hashtbl.find_opt connection.pending req
    | None -> None
  in
  let handler =
    match waiter with
    | Some (slot, condition) ->
        slot := Some json;
        Condition.signal condition;
        None
    | None -> (
        match connection.handler with
        | Some handler -> Some handler
        | None ->
            Queue.add json connection.inbox;
            None)
  in
  Mutex.unlock connection.pending_mutex;
  match handler with Some handler -> (try handler json with _ -> ()) | None -> ()

let cleanup_connection registry connection =
  if connection.alive then begin
    connection.alive <- false;
    Mutex.lock connection.pending_mutex;
    Hashtbl.iter
      (fun _ (_, condition) -> Condition.broadcast condition)
      connection.pending;
    Mutex.unlock connection.pending_mutex;
    Mutex.lock registry.mutex;
    (match Hashtbl.find_opt registry.machines connection.machine with
     | Some entry ->
         if entry.connection == Some connection then entry.connection <- None
     | None -> ());
    (match Hashtbl.find_opt registry.drivers connection.machine with
     | Some driver ->
         if driver.driver_connection == Some connection then
           driver.driver_connection <- None
     | None -> ());
    Mutex.unlock registry.mutex
  end

let reader_loop registry connection =
  (try
     while connection.alive do
       let bytes = read_frames connection.carrier connection.ciphers in
       match Json.parse bytes with
       | Ok json ->
           (* A second hello is as bad as any other invalid message. *)
           if string_field json "type" = Some "hello" then raise Refused;
           dispatch_message connection json
       | Error _ -> raise Refused
     done
   with _ -> ());
  cleanup_connection registry connection

(* One RPC to the worker, awaiting the reply carrying the same req.
   [build] receives the req id. *)
let rpc connection build =
  if not connection.alive then None
  else begin
    Mutex.lock connection.pending_mutex;
    let req = connection.next_req in
    connection.next_req <- req + 1;
    let slot = ref None in
    let condition = Condition.create () in
    Hashtbl.replace connection.pending req (slot, condition);
    Mutex.unlock connection.pending_mutex;
    let sent =
      try
        send_message connection (build req);
        true
      with _ -> false
    in
    if not sent then begin
      Mutex.lock connection.pending_mutex;
      Hashtbl.remove connection.pending req;
      Mutex.unlock connection.pending_mutex;
      None
    end
    else begin
      Mutex.lock connection.pending_mutex;
      while !slot = None && connection.alive do
        Condition.wait condition connection.pending_mutex
      done;
      Hashtbl.remove connection.pending req;
      let result = !slot in
      Mutex.unlock connection.pending_mutex;
      result
    end
  end

(* --- driver (driver.ts): process start/attach/kill over a served
   connection, reconciled against each hello's process list. --- *)

let int_field json name =
  match Json.find name json with Some value -> Json.as_int value | None -> None

let uuid () =
  let bytes = random_bytes 16 in
  let hex = Buffer.create 36 in
  String.iteri
    (fun i c ->
      if i = 4 || i = 6 || i = 8 || i = 10 then Buffer.add_char hex '-';
      let c =
        if i = 6 then Char.chr ((Char.code c land 0x0f) lor 0x40)
        else if i = 8 then Char.chr ((Char.code c land 0x3f) lor 0x80)
        else c
      in
      Printf.bprintf hex "%02x" (Char.code c))
    bytes;
  Buffer.contents hex

let rec driver_create registry machine =
  Mutex.lock registry.mutex;
  let driver =
    match Hashtbl.find_opt registry.drivers machine with
    | Some driver -> driver
    | None ->
        let driver =
          {
            driver_registry = registry;
            driver_machine = machine;
            processes = Hashtbl.create 16;
            driver_mutex = Mutex.create ();
            driver_connection = None;
            driver_instance = None;
            on_output = None;
            on_lost = None;
          }
        in
        Hashtbl.replace registry.drivers machine driver;
        driver
  in
  Mutex.unlock registry.mutex;
  (match entry_of registry machine with
   | Some { connection = Some connection; _ } when connection.alive ->
       driver_connect driver connection
   | _ -> ());
  driver

and driver_connect driver connection =
  Mutex.lock driver.driver_mutex;
  let restarted =
    match driver.driver_instance with
    | Some instance -> instance <> connection.hello.instance
    | None -> false
  in
  driver.driver_instance <- Some connection.hello.instance;
  driver.driver_connection <- Some connection;
  let listed =
    match Json.find "processes" connection.hello.raw with
    | Some (Json.Array items) -> items
    | _ -> []
  in
  let listed_ids =
    List.filter_map (fun item -> string_field item "id") listed
  in
  (* Unknown processes are stopped and forgotten. *)
  List.iter
    (fun item ->
      match string_field item "id" with
      | Some id when not (Hashtbl.mem driver.processes id) ->
          if string_field item "state" = Some "running" then
            (try
               send_message connection
                 (Json.Object
                    [
                      ("type", Json.String "kill");
                      ("id", Json.String id);
                      ("signal", Json.String "SIGKILL");
                    ])
             with _ -> ());
          (try
             send_message connection
               (Json.Object
                  [ ("type", Json.String "release"); ("id", Json.String id) ])
           with _ -> ())
      | _ -> ())
    listed;
  let lost = ref [] in
  Hashtbl.iter
    (fun id process ->
      if List.mem id listed_ids && not restarted then begin
        (match
           List.find_opt (fun item -> string_field item "id" = Some id) listed
         with
         | Some item ->
             (match int_field item "pid" with
              | Some pid -> process.pid <- Some pid
              | None -> ())
         | None -> ());
        try
          send_message connection
            (Json.Object
               [
                 ("type", Json.String "attach");
                 ("id", Json.String id);
                 ("from", Json.Number (string_of_int process.delivered));
               ])
        with _ -> ()
      end
      else begin
        let reason =
          if process.pid = None && not restarted then "not-sent"
          else if restarted then "restarted"
          else "missing"
        in
        lost := (id, process, reason) :: !lost
      end)
    driver.processes;
  List.iter
    (fun (id, process, reason) ->
      Hashtbl.remove driver.processes id;
      let message =
        match reason with
        | "restarted" ->
            Printf.sprintf "%s's worker restarted, the process was lost"
              driver.driver_machine
        | "missing" ->
            Printf.sprintf "%s's worker no longer has the process"
              driver.driver_machine
        | _ ->
            Printf.sprintf "%s is offline, command not sent"
              driver.driver_machine
      in
      if process.started_error = None then
        process.started_error <- Some message;
      if process.exit = None then
        process.exit <-
          Some
            (Json.Object
               [
                 ("type", Json.String "exit");
                 ("id", Json.String id);
                 ("code", Json.Null);
                 ("signal", Json.String "SIGKILL");
                 ("bytes", Json.Number (string_of_int process.delivered));
               ]);
      match driver.on_lost with
      | Some on_lost -> (try on_lost id message with _ -> ())
      | None -> ())
    !lost;
  Mutex.unlock driver.driver_mutex;
  connection.handler <-
    Some
      (fun json ->
        match (string_field json "type", string_field json "id") with
        | Some "started", Some id ->
            Mutex.lock driver.driver_mutex;
            (match Hashtbl.find_opt driver.processes id with
             | Some process -> process.pid <- int_field json "pid"
             | None -> ());
            Mutex.unlock driver.driver_mutex
        | Some "failed", Some id -> (
            match string_field json "request" with
            | Some "start" ->
                Mutex.lock driver.driver_mutex;
                (match Hashtbl.find_opt driver.processes id with
                 | Some process ->
                     process.started_error <-
                       Some
                         (Option.value (string_field json "message")
                            ~default:"start failed");
                     Hashtbl.remove driver.processes id
                 | None -> ());
                Mutex.unlock driver.driver_mutex
            | Some "kill" ->
                let from =
                  Mutex.lock driver.driver_mutex;
                  let from =
                    match Hashtbl.find_opt driver.processes id with
                    | Some process -> process.delivered
                    | None -> 0
                  in
                  Mutex.unlock driver.driver_mutex;
                  from
                in
                (try
                   send_message connection
                     (Json.Object
                        [
                          ("type", Json.String "attach");
                          ("id", Json.String id);
                          ("from", Json.Number (string_of_int from));
                        ])
                 with _ -> ())
            | Some "attach" ->
                (try
                   send_message connection
                     (Json.Object
                        [
                          ("type", Json.String "kill");
                          ("id", Json.String id);
                          ("signal", Json.String "SIGKILL");
                        ]);
                   send_message connection
                     (Json.Object
                        [
                          ("type", Json.String "release");
                          ("id", Json.String id);
                        ])
                 with _ -> ());
                Mutex.lock driver.driver_mutex;
                (match Hashtbl.find_opt driver.processes id with
                 | Some process ->
                     let message =
                       Printf.sprintf
                         "%s's worker refused to resume the process: %s"
                         driver.driver_machine
                         (Option.value (string_field json "message")
                            ~default:"")
                     in
                     process.started_error <- Some message;
                     Hashtbl.remove driver.processes id;
                     (match driver.on_lost with
                      | Some on_lost -> (try on_lost id message with _ -> ())
                      | None -> ())
                 | None -> ());
                Mutex.unlock driver.driver_mutex
            | _ -> ())
        | Some "output", Some id ->
            Mutex.lock driver.driver_mutex;
            (match Hashtbl.find_opt driver.processes id with
             | Some process ->
                 let offset = Option.value (int_field json "offset") ~default:0 in
                 let data =
                   match Json.find "data" json with
                   | Some (Json.String encoded) ->
                       Option.value (base64_decode encoded) ~default:""
                   | _ -> ""
                 in
                 if offset <= process.delivered then begin
                   let skip = process.delivered - offset in
                   if skip < String.length data then begin
                     let fresh =
                       String.sub data skip (String.length data - skip)
                     in
                     process.delivered <- process.delivered + String.length fresh;
                     Buffer.add_string process.output fresh;
                     match driver.on_output with
                     | Some on_output ->
                         (try
                            on_output id
                              (Option.value (string_field json "stream")
                                 ~default:"stdout")
                              fresh
                          with _ -> ())
                     | None -> ()
                   end
                 end
             | None -> ());
            Mutex.unlock driver.driver_mutex
        | Some "exit", Some id ->
            Mutex.lock driver.driver_mutex;
            let process = Hashtbl.find_opt driver.processes id in
            let bytes = Option.value (int_field json "bytes") ~default:0 in
            let need_attach =
              match process with
              | Some process -> bytes > process.delivered
              | None -> false
            in
            let from =
              match process with Some process -> process.delivered | None -> 0
            in
            if not need_attach then
              (match process with
               | Some process -> process.exit <- Some json
               | None -> ());
            Mutex.unlock driver.driver_mutex;
            if need_attach then
              (try
                 send_message connection
                   (Json.Object
                      [
                        ("type", Json.String "attach");
                        ("id", Json.String id);
                        ("from", Json.Number (string_of_int from));
                      ])
               with _ -> ())
            else
              (try
                 send_message connection
                   (Json.Object
                      [
                        ("type", Json.String "release");
                        ("id", Json.String id);
                      ])
               with _ -> ())
        | _ -> ())

let driver_start driver ~argv ~cwd ?(env = []) ?(stdin = false) ?output_file () =
  match driver.driver_connection with
  | Some connection when connection.alive ->
      if
        output_file <> None
        && not (List.mem "output-file" connection.hello.capabilities)
      then
        Error
          (Printf.sprintf
             "%s's worker does not support output-file; update \
              opencode-worker on that machine"
             driver.driver_machine)
      else begin
        let id = uuid () in
        let process =
          {
            process_id = id;
            pid = None;
            started_error = None;
            exit = None;
            delivered = 0;
            output = Buffer.create 4096;
          }
        in
        Mutex.lock driver.driver_mutex;
        Hashtbl.replace driver.processes id process;
        Mutex.unlock driver.driver_mutex;
        let message =
          Json.Object
            ([
               ("type", Json.String "start");
               ("id", Json.String id);
               ( "argv",
                 Json.Array (List.map (fun arg -> Json.String arg) argv) );
               ("cwd", Json.String cwd);
               ( "env",
                 Json.Object
                   (List.map (fun (k, v) -> (k, Json.String v)) env) );
               ("stdin", Json.Bool stdin);
             ]
            @
            match output_file with
            | Some path -> [ ("outputFile", Json.String path) ]
            | None -> [])
        in
        (try send_message connection message
         with _ ->
           Mutex.lock driver.driver_mutex;
           Hashtbl.remove driver.processes id;
           Mutex.unlock driver.driver_mutex;
           raise Refused);
        (* Wait for started/failed; connection loss keeps waiting for a
           reconnect hello to settle it (START_GRACE in driver.ts is
           bounded by the caller's timeout here). *)
        let deadline = Unix.gettimeofday () +. 15.0 in
        let rec wait () =
          Mutex.lock driver.driver_mutex;
          let state = (process.pid, process.started_error) in
          Mutex.unlock driver.driver_mutex;
          match state with
          | Some pid, _ -> Ok (id, pid)
          | None, Some message -> Error message
          | None, None ->
              if Unix.gettimeofday () > deadline then
                Error
                  (Printf.sprintf
                     "Lost connection to %s. The command may or may not \
                      have started."
                     driver.driver_machine)
              else begin
                Thread.delay 0.005;
                wait ()
              end
        in
        wait ()
      end
  | _ ->
      Error
        (Printf.sprintf "%s is offline, command not sent" driver.driver_machine)

let driver_attach driver id =
  match driver.driver_connection with
  | Some connection when connection.alive ->
      Mutex.lock driver.driver_mutex;
      let from =
        match Hashtbl.find_opt driver.processes id with
        | Some process -> process.delivered
        | None -> 0
      in
      Mutex.unlock driver.driver_mutex;
      (try
         send_message connection
           (Json.Object
              [
                ("type", Json.String "attach");
                ("id", Json.String id);
                ("from", Json.Number (string_of_int from));
              ]);
         true
       with _ -> false)
  | _ -> false

let driver_kill driver id signal =
  if not (List.mem signal [ "SIGTERM"; "SIGKILL"; "SIGINT" ]) then false
  else
    match driver.driver_connection with
    | Some connection when connection.alive ->
        (try
           send_message connection
             (Json.Object
                [
                  ("type", Json.String "kill");
                  ("id", Json.String id);
                  ("signal", Json.String signal);
                ]);
           true
         with _ -> false)
    | _ -> false

let driver_release driver id =
  Mutex.lock driver.driver_mutex;
  Hashtbl.remove driver.processes id;
  Mutex.unlock driver.driver_mutex;
  match driver.driver_connection with
  | Some connection when connection.alive ->
      (try
         send_message connection
           (Json.Object
              [ ("type", Json.String "release"); ("id", Json.String id) ])
       with _ -> ())
  | _ -> ()

let driver_stdin driver id data =
  match driver.driver_connection with
  | Some connection when connection.alive -> (
      match
        rpc connection (fun req ->
            Json.Object
              [
                ("type", Json.String "stdin");
                ("id", Json.String id);
                ("req", Json.Number (string_of_int req));
                ( "data",
                  match data with
                  | Some bytes -> Json.String (base64_encode bytes)
                  | None -> Json.Null );
              ])
      with
      | Some reply -> (
          match Json.find "ok" reply with
          | Some (Json.Bool true) -> Ok ()
          | _ ->
              Error
                (Option.value (string_field reply "message")
                   ~default:"stdin failed"))
      | None ->
          Error
            (Printf.sprintf
               "Lost connection to %s. The stdin operation's outcome is \
                unknown."
               driver.driver_machine))
  | _ ->
      Error
        (Printf.sprintf "%s is offline, command not sent" driver.driver_machine)

let driver_wait_exit driver id =
  let rec wait () =
    Mutex.lock driver.driver_mutex;
    let process = Hashtbl.find_opt driver.processes id in
    Mutex.unlock driver.driver_mutex;
    match process with
    | None -> None
    | Some process -> (
        match process.exit with
        | Some exit -> Some exit
        | None ->
            Thread.delay 0.005;
            wait ())
  in
  wait ()

let driver_output driver id =
  Mutex.lock driver.driver_mutex;
  let output =
    match Hashtbl.find_opt driver.processes id with
    | Some process -> Buffer.contents process.output
    | None -> ""
  in
  Mutex.unlock driver.driver_mutex;
  output

(* Full home-side serve: handshake + hello within the deadline, then
   register the connection and start its reader. Protocol-mismatch
   hellos get the hello-refused hint before refusal (link.ts). *)
(* --- hibernation persist/resume (link.ts Resumable + resume,
   workerd-machine-link.ts attachment) ---

   What [resume] needs to carry on a link [serve] was serving, with no
   handshake and no hello: the machine the handshake proved, the hello
   the driver is given, and both ciphers as they stand. Its JSON form
   fits a Durable Object WebSocket attachment (2,048-byte limit). The
   transport inside is a live key and nonce: whoever holds it must
   keep a single copy in use. Cipher keys are base64url and nonces
   decimal strings, so a nonce past 2^53 keeps every digit. *)

type resumable = {
  res_machine : string;
  res_hello : hello;
  (* The worker key the handshake proved, base64url. Absent in a state
     saved before it was carried. *)
  res_key : string option;
  res_transport : Noise.snapshot;
  (* Present on protocol 4 (mux-v1) links so a hibernating socket
     restores channel 1 credits and IDs. *)
  mux_state : Mux.resumable_state option;
}

let cipher_state_json key nonce =
  Json.Object
    [
      ("key", Json.String (base64url_encode key));
      ("nonce", Json.String (Int64.to_string nonce));
    ]

let resumable_json state =
  Json.Object
    ([
       ("machine", Json.String state.res_machine);
       ("hello", state.res_hello.raw);
     ]
    @ (match state.res_key with
       | Some key -> [ ("key", Json.String key) ]
       | None -> [])
    @ [
        ( "transport",
          Json.Object
            [
              ( "send",
                cipher_state_json state.res_transport.Noise.send_key
                  state.res_transport.Noise.send_nonce );
              ( "receive",
                cipher_state_json state.res_transport.Noise.receive_key
                  state.res_transport.Noise.receive_nonce );
            ] );
      ]
    @
    match state.mux_state with
    | None -> []
    | Some mux ->
        [
          ( "mux",
            Json.Object
              [
                ("cs", Json.Number (string_of_int mux.Mux.cs));
                ("cr", Json.Number (string_of_int mux.Mux.cr));
                ("cc", Json.Number (string_of_int mux.Mux.cc));
                ("cw", Json.Number (string_of_int mux.Mux.cw));
                ("nc", Json.Number (string_of_int mux.Mux.nc));
                ("lr", Json.Number (string_of_int mux.Mux.lr));
                ("mb", Json.Number (string_of_int mux.Mux.mb));
                ("ps", Json.Bool mux.Mux.ps);
              ] );
        ])

let int_in_range json name low high =
  match Json.find name json with
  | Some value -> (
      match Json.as_int value with
      | Some n when n >= low && n <= high -> Some n
      | _ -> None)
  | None -> None

let parse_cipher_state json =
  match (string_field json "key", string_field json "nonce") with
  | Some key, Some nonce -> (
      match (base64url_decode key, Int64.of_string_opt nonce) with
      | Some key, Some nonce when String.length key = 32 && nonce >= 0L ->
          Some (key, nonce)
      | _ -> None)
  | _ -> None

let parse_resumable json =
  match
    ( string_field json "machine",
      Json.find "hello" json,
      Json.find "transport" json )
  with
  | Some machine, Some hello_json, Some transport -> (
      match parse_hello (Json.to_string hello_json) with
      | Error _ -> None
      | Ok hello -> (
          match
            ( Json.find "send" transport,
              Json.find "receive" transport )
          with
          | Some send, Some receive -> (
              match (parse_cipher_state send, parse_cipher_state receive) with
              | Some (send_key, send_nonce), Some (receive_key, receive_nonce)
                ->
                  let mux =
                    match Json.find "mux" json with
                    | None -> Some None
                    | Some mux_json -> (
                        match
                          ( int_in_range mux_json "cs" 0 Mux.max_window,
                            int_in_range mux_json "cr" 0 Mux.max_window,
                            int_in_range mux_json "cc" 0 Mux.max_window,
                            int_in_range mux_json "cw"
                              Mux.initial_control_credit Mux.max_window,
                            int_in_range mux_json "nc" 2 Mux.max_window,
                            int_in_range mux_json "lr" 0 Mux.max_window,
                            int_in_range mux_json "mb" 1024 Mux.max_payload,
                            Json.find "ps" mux_json )
                        with
                        | ( Some cs,
                            Some cr,
                            Some cc,
                            Some cw,
                            Some nc,
                            Some lr,
                            Some mb,
                            Some (Json.Bool ps) ) ->
                            Some
                              (Some
                                 { Mux.cs; cr; cc; cw; nc; lr; mb; ps })
                        | _ -> None)
                  in
                  Option.map
                    (fun mux_state ->
                      {
                        res_machine = machine;
                        res_hello = hello;
                        res_key = string_field json "key";
                        res_transport =
                          {
                            Noise.send_key;
                            send_nonce;
                            receive_key;
                            receive_nonce;
                          };
                        mux_state;
                      })
                    mux
              | _ -> None)
          | _ -> None))
  | _ -> None

(* A link's state in a socket's attachment, with its version, so an
   attachment from another version is not resumed. *)
let attachment_json state =
  match resumable_json state with
  | Json.Object fields -> Json.Object (("v", Json.Number "1") :: fields)
  | json -> json

let parse_attachment json =
  match Json.find "v" json with
  | Some value when Json.as_int value = Some 1 -> parse_resumable json
  | _ -> None

(* The sockets some live holder claims, so a second holder over the
   same state leaves them alone: two copies of one link's ciphers
   would encrypt under the same key and nonce. Keyed by the state id
   the caller supplies (a Durable Object's ctx on workerd). *)
let claimed_sockets : (string, (string, unit) Hashtbl.t) Hashtbl.t =
  Hashtbl.create 4

let claim_socket ~state_id ~socket_id =
  let sockets =
    match Hashtbl.find_opt claimed_sockets state_id with
    | Some sockets -> sockets
    | None ->
        let sockets = Hashtbl.create 4 in
        Hashtbl.replace claimed_sockets state_id sockets;
        sockets
  in
  if Hashtbl.mem sockets socket_id then false
  else begin
    Hashtbl.replace sockets socket_id ();
    true
  end

let release_socket ~state_id ~socket_id =
  match Hashtbl.find_opt claimed_sockets state_id with
  | Some sockets -> Hashtbl.remove sockets socket_id
  | None -> ()

(* A link past its hello: its frames or mux session, and [persist]
   told of every cipher change from now on. [persist] is called with
   the state once its hello is read, then after every transport
   message it encrypts or decrypts; [None] while a message is half
   across in either direction. *)
let open_connection registry carrier ~machine ~key ~hello ~ciphers
    ?mux_state ?(send_settings = true) ?persist ?budgets () =
  let is_mux = hello.protocol = 4 in
  let sending = ref false in
  let receiving = ref false in
  let cleared = ref false in
  let connection =
    {
      machine;
      key = Option.value key ~default:"";
      hello;
      carrier;
      ciphers;
      alive = true;
      pending = Hashtbl.create 16;
      pending_mutex = Mutex.create ();
      next_req = 0;
      inbox = Queue.create ();
      mux = None;
      handler = None;
      links =
        (let links = Hashtbl.create 4 in
         (match Json.find "links" hello.raw with
          | Some (Json.Array items) ->
              List.iter
                (function
                  | Json.String link -> Hashtbl.replace links link ()
                  | _ -> ())
                items
          | _ -> ());
         links);
    }
  in
  let clear () =
    match persist with
    | None -> ()
    | Some persist ->
        if not !cleared then begin
          cleared := true;
          persist None
        end
  in
  let save () =
    match persist with
    | None -> ()
    | Some persist ->
        if !sending || !receiving then clear ()
        else
          let mux_snapshot =
            if is_mux then
              match connection.mux with
              | Some mux -> Mux.snapshot mux
              | None -> None
            else None
          in
          if is_mux && mux_snapshot = None then clear ()
          else
            (* A failed cipher ends the link: nothing is resumable. *)
            match Noise.transport_snapshot ciphers.transport with
            | Error _ -> clear ()
            | Ok transport ->
                cleared := false;
                persist
                  (Some
                     {
                       res_machine = machine;
                       res_hello = hello;
                       res_key = key;
                       res_transport = transport;
                       mux_state = mux_snapshot;
                     })
  in
  (match persist with
   | None -> ()
   | Some _ ->
       ciphers.on_encrypt <-
         Some
           (fun plaintext ->
             sending :=
               (if is_mux then Mux.continues plaintext
                else frame_continues plaintext);
             (* On mux links, clear immediately so a mid-turn state
                never persists an un-applied frame; the mux session
                calls save again after applying it. *)
             if is_mux then clear () else save ());
       ciphers.on_decrypt <-
         Some
           (fun plaintext ->
             receiving :=
               (if is_mux then Mux.continues plaintext
                else frame_continues plaintext);
             if is_mux then clear () else save ()));
  if is_mux then begin
    let relayed = connection_relayed connection in
    connection.mux <-
      Some
        (Mux.open_session carrier ciphers ~role:Mux.Home
           ?budgets ~relayed ~send_settings ?initial_state:mux_state
           ~on_control:(fun bytes ->
             match Json.parse bytes with
             | Ok json ->
                 if string_field json "type" = Some "hello" then
                   raise Refused;
                 dispatch_message connection json
             | Error _ -> raise Refused)
           ~on_close:(fun () -> cleanup_connection registry connection)
           ~on_state_change:save ())
  end;
  Mutex.lock registry.mutex;
  (match Hashtbl.find_opt registry.machines machine with
   | Some entry ->
       (match entry.connection with
        | Some old -> old.alive <- false
        | None -> ());
       entry.connection <- Some connection;
       entry.refused <- None
   | None ->
       Mutex.unlock registry.mutex;
       raise Refused);
  Mutex.unlock registry.mutex;
  (match connection.mux with
   | Some _ -> ()
   | None -> ignore (Thread.create (reader_loop registry) connection));
  (match Hashtbl.find_opt registry.drivers machine with
   | Some driver -> driver_connect driver connection
   | None -> ());
  save ();
  connection

(* The home's side of a connection to a worker. Runs the handshake,
   then requires the worker's first message to be a valid hello.
   [hello_refused] is called once a hello-refused hint has been handed
   to the carrier, so an endpoint that drops refused handshakes at
   once can close gracefully and let the hint reach the worker. *)
let serve ?persist ?hello_refused ?budgets registry carrier =
  let machine, key, ciphers =
    accept_handshake carrier ~identity:registry.identity
      ~authenticate:(authenticate registry) ()
  in
  let first = read_frames carrier ciphers in
  match parse_hello first with
  | Error refusal ->
      Mutex.lock registry.mutex;
      (match Hashtbl.find_opt registry.machines machine with
       | Some entry -> entry.refused <- Some refusal
       | None -> ());
      Mutex.unlock registry.mutex;
      (match refusal with
       | Protocol_mismatch { worker; _ } ->
           let hint =
             Json.Object
               ([
                  ("type", Json.String "hello-refused");
                  ("reason", Json.String "protocol-mismatch");
                  ("minProtocol", Json.Number (string_of_int protocol_min));
                  ("maxProtocol", Json.Number (string_of_int protocol_max));
                ]
               @
               if worker < protocol_min then
                 [ ("recommendedVersion", Json.String worker_version) ]
               else [])
           in
           (try write_frames carrier ciphers (Json.to_string hint) with _ -> ());
           (match hello_refused with
            | Some hook -> (try hook () with _ -> ())
            | None -> ())
       | Protocol_error -> ());
      raise Refused
  | Ok hello ->
      open_connection registry carrier ~machine ~key:(Some key) ~hello
        ~ciphers ?persist ?budgets ()

(* Carries on a link [serve] was serving, from the state [persist]
   last saved, over the same carrier: no handshake and no hello, so
   the worker sees nothing happen. [Refused] when the state holds no
   usable cipher, or a protocol 4 hello without mux state. The caller
   must have stopped the copy it resumes from, and [interval] must be
   the one the link was served with. *)
let resume ?persist ?budgets ?(interval = rekey_interval) registry carrier
    state =
  match Noise.restore_transport state.res_transport with
  | Error _ -> raise Refused
  | Ok transport ->
      if state.res_hello.protocol = 4 && state.mux_state = None then raise Refused;
      (* Only the count since the last rekey matters, and it stays
         exact however large the nonce. *)
      let ciphers =
        make_ciphers ~interval
          ~sent:
            (Int64.to_int
               (Int64.rem state.res_transport.Noise.send_nonce
                  (Int64.of_int interval)))
          ~received:
            (Int64.to_int
               (Int64.rem state.res_transport.Noise.receive_nonce
                  (Int64.of_int interval)))
          transport
      in
      open_connection registry carrier ~machine:state.res_machine
        ~key:state.res_key ~hello:state.res_hello ~ciphers ?mux_state:state.mux_state
        ~send_settings:false ?persist ?budgets ()

let connection_of registry name =
  match entry_of registry name with
  | Some { connection = Some connection; _ } when connection.alive ->
      Some connection
  | _ -> None

(* --- peer links and forwards (machines.ts link/forward/unforward,
   driver.ts peer, wire.ts PeerCall) --- *)

type peer_error =
  | Peer_failed of string (* machine, reason in message *)
  | Peer_not_sent of string
  | Peer_unknown of string

let peer_error_message = function
  | Peer_failed message | Peer_not_sent message | Peer_unknown message ->
      message

(* One peer request on the machine's current connection, waiting for
   its peer reply (driver.ts peer). A lost connection mid-request is
   Unknown: the worker may still be doing what it was asked. *)
let peer_call registry name fields =
  match connection_of registry name with
  | None -> Error (Peer_not_sent (name ^ " is not connected"))
  | Some connection -> (
      match
        rpc connection (fun req ->
            Json.Object
              (fields @ [ ("req", Json.Number (string_of_int req)) ]))
      with
      | None -> Error (Peer_unknown (name ^ " connection lost"))
      | Some reply -> (
          match Json.find "ok" reply with
          | Some (Json.Bool true) ->
              (match
                 ( string_field (Json.Object fields) "type",
                   string_field (Json.Object fields) "link" )
               with
               | (Some ("peer-accept" | "peer-connect"), Some link) ->
                   Hashtbl.replace connection.links link ()
               | Some "peer-close", Some link ->
                   Hashtbl.remove connection.links link
               | _ -> ());
              Ok ()
          | Some (Json.Bool false) ->
              Error
                (Peer_failed
                   (Option.value (string_field reply "message")
                      ~default:"peer request failed"))
          | _ -> Error (Peer_unknown (name ^ " answered unexpectedly"))))

let peer_revoke registry name token =
  (* Best effort and bounded (machines.ts revoke): never block the
     caller on a worker that does not answer. *)
  ignore
    (Thread.create
       (fun () ->
         ignore
           (peer_call registry name
              [
                ("type", Json.String "peer-revoke");
                ("token", Json.String token);
              ]))
       ())

let paired_key registry name =
  match entry_of registry name with
  | None -> Error (Peer_failed ("No machine named \"" ^ name ^ "\"."))
  | Some { key = None; _ } -> Error (Peer_failed "not paired")
  | Some { key = Some key; _ } -> Ok key

(* The peer link between two machines, opened when there is none
   (machines.ts link): the to worker accepts, the from worker dials,
   both naming the link and the other worker's key. *)
let peer_link registry from_name to_name =
  if from_name = to_name then
    Error (Peer_failed "both ends are on the same machine")
  else
    match (paired_key registry from_name, paired_key registry to_name) with
    | Error error, _ | _, Error error -> Error error
    | Ok from_key, Ok to_key ->
        Mutex.lock registry.linking_mutex;
        let pair =
          String.concat " " (List.sort String.compare [ from_name; to_name ])
        in
        let current =
          Mutex.lock registry.peer_mutex;
          let current = Hashtbl.find_opt registry.peer_links pair in
          Mutex.unlock registry.peer_mutex;
          current
        in
        let up name link =
          match connection_of registry name with
          | Some connection -> Hashtbl.mem connection.links link
          | None -> false
        in
        let result =
          match current with
          | Some link when up from_name link && up to_name link -> Ok link
          | _ ->
              (match current with
               | Some link ->
                   Mutex.lock registry.peer_mutex;
                   Hashtbl.remove registry.peer_links pair;
                   Mutex.unlock registry.peer_mutex;
                   List.iter
                     (fun name ->
                       ignore
                         (peer_call registry name
                            [
                              ("type", Json.String "peer-close");
                              ("link", Json.String link);
                            ]))
                     [ from_name; to_name ]
               | None -> ());
              let link = uuid () in
              let accept_result = ref (Error (Peer_unknown "pending")) in
              let accept_thread =
                Thread.create
                  (fun () ->
                    accept_result :=
                      peer_call registry to_name
                        [
                          ("type", Json.String "peer-accept");
                          ("link", Json.String link);
                          ("key", Json.String from_key);
                        ])
                  ()
              in
              let connect_result =
                peer_call registry from_name
                  [
                    ("type", Json.String "peer-connect");
                    ("link", Json.String link);
                    ("key", Json.String to_key);
                  ]
              in
              Thread.join accept_thread;
              (match (!accept_result, connect_result) with
               | Ok (), Ok () ->
                   Mutex.lock registry.peer_mutex;
                   Hashtbl.replace registry.peer_links pair link;
                   Mutex.unlock registry.peer_mutex;
                   Ok link
               | Error error, _ | _, Error error ->
                   List.iter
                     (fun name ->
                       ignore
                         (peer_call registry name
                            [
                              ("type", Json.String "peer-close");
                              ("link", Json.String link);
                            ]))
                     [ from_name; to_name ];
                   Error error)
        in
        Mutex.unlock registry.linking_mutex;
        result

(* Maps from's loopback port to to's over their peer link, returning
   the forward's id (machines.ts forward): peer-allow on the far
   side first, then peer-forward listening on the near side, both
   presenting the home's grant token. *)
let forward registry ~from:(from_name, from_port) ~to_:(to_name, to_port) =
  match peer_link registry from_name to_name with
  | Error error -> Error error
  | Ok link ->
      let grant = base64url_encode (random_bytes 32) in
      let allow =
        peer_call registry to_name
          [
            ("type", Json.String "peer-allow");
            ("link", Json.String link);
            ("token", Json.String grant);
            ("port", Json.Number (string_of_int to_port));
          ]
      in
      (match allow with
       | Error error ->
           peer_revoke registry to_name grant;
           Error error
       | Ok () -> (
           match
             peer_call registry from_name
               [
                 ("type", Json.String "peer-forward");
                 ("link", Json.String link);
                 ("token", Json.String grant);
                 ("port", Json.Number (string_of_int from_port));
               ]
           with
           | Error error ->
               (* A listener may already be up when the answer was
                  lost, so both ends are revoked then. *)
               peer_revoke registry to_name grant;
               (match error with
                | Peer_unknown _ -> peer_revoke registry from_name grant
                | _ -> ());
               Error error
           | Ok () ->
               let id = uuid () in
               Mutex.lock registry.peer_mutex;
               Hashtbl.replace registry.forwards id
                 (from_name, to_name, grant);
               Mutex.unlock registry.peer_mutex;
               Ok id))

(* Ends a forward. False when there was no such forward. *)
let unforward registry id =
  Mutex.lock registry.peer_mutex;
  let forward = Hashtbl.find_opt registry.forwards id in
  (match forward with
   | Some _ -> Hashtbl.remove registry.forwards id
   | None -> ());
  Mutex.unlock registry.peer_mutex;
  match forward with
  | None -> false
  | Some (from_name, to_name, grant) ->
      peer_revoke registry from_name grant;
      peer_revoke registry to_name grant;
      true

let active_forwards registry =
  Mutex.lock registry.peer_mutex;
  let count = Hashtbl.length registry.forwards in
  Mutex.unlock registry.peer_mutex;
  count

type fs_error = { kind : string; message : string; actual : string option }

type fs_result = (Json.t, fs_error) result

let fs_call connection fields =
  match
    rpc connection (fun req ->
        Json.Object
          (("type", Json.String "fs")
           :: ("req", Json.Number (string_of_int req))
           :: fields))
  with
  | None -> Error { kind = "failed"; message = "machine is offline"; actual = None }
  | Some reply -> (
      match Json.find "ok" reply with
      | Some (Json.Bool true) ->
          Ok (Option.value (Json.find "result" reply) ~default:Json.Null)
      | _ ->
          let error = Json.find "error" reply in
          Error
            {
              kind =
                (match error with
                 | Some error ->
                     Option.value (string_field error "kind") ~default:"failed"
                 | None -> "failed");
              message =
                (match error with
                 | Some error ->
                     Option.value (string_field error "message")
                       ~default:"file operation failed"
                 | None -> "file operation failed");
              actual =
                (match error with
                 | Some error -> string_field error "actual"
                 | None -> None);
            })

let fs_stat connection path =
  fs_call connection [ ("call", Json.String "stat"); ("path", Json.String path) ]

let fs_list connection path =
  fs_call connection [ ("call", Json.String "list"); ("path", Json.String path) ]

let fs_read connection path ?range () =
  let fields =
    [ ("call", Json.String "read"); ("path", Json.String path) ]
    @
    match range with
    | Some (offset, length) ->
        [
          ( "range",
            Json.Object
              [
                ("offset", Json.Number (string_of_int offset));
                ("length", Json.Number (string_of_int length));
              ] );
        ]
    | None -> []
  in
  match fs_call connection fields with
  | Error _ as error -> error
  | Ok result -> (
      match (Json.find "info" result, Json.find "bytes" result) with
      | Some info, Some (Json.String encoded) -> (
          match base64_decode encoded with
          | Some bytes -> Ok (info, bytes)
          | None ->
              Error
                { kind = "failed"; message = "invalid base64 in read result"; actual = None })
      | _ ->
          Error
            { kind = "failed"; message = "invalid read result"; actual = None })

(* --- bulk over mux (driver.ts openBulkRead/bulkWriteStream) --- *)

let bulk_threshold = 64 * 1024
let max_buffered_bulk_read = 64 * 1024 * 1024

let mux_fs_error error =
  match error with
  | Mux.Channel_error { fs_error = Some fs; _ } ->
      {
        kind = Option.value (string_field fs "kind") ~default:"failed";
        message = Option.value (string_field fs "message") ~default:"failed";
        actual = string_field fs "actual";
      }
  | Mux.Channel_error { message; _ } ->
      { kind = "failed"; message; actual = None }
  | _ -> { kind = "failed"; message = "channel error"; actual = None }

let bulk_read connection path ?range () =
  match connection.mux with
  | None ->
      Error { kind = "failed"; message = "Link does not support mux bulk"; actual = None }
  | Some mux -> (
      try
        let channel =
          Mux.open_channel mux
            (Mux.Bulk_read
               { path; range; initial_credit = Mux.per_channel_bulk_credit })
        in
        let info =
          match channel.Mux.ack with
          | Mux.Ack_ok { info = Some info; _ } -> info
          | _ ->
              Mux.channel_reset channel Mux.Reset_code.protocol_error
                (Some "missing FileInfo on bulk-read ack");
              raise
                (Mux.channel_error Mux.Reset_code.protocol_error
                   "Worker omitted FileInfo on bulk-read")
        in
        let size =
          match Json.find "size" info with
          | Some value -> Option.value (Json.as_int value) ~default:0
          | None -> 0
        in
        let expected =
          match range with
          | None -> size
          | Some (offset, length) -> min (max 0 (size - offset)) length
        in
        if expected > max_buffered_bulk_read then begin
          Mux.channel_reset channel Mux.Reset_code.cancel (Some "Read finished");
          Error
            {
              kind = "failed";
              message =
                Printf.sprintf
                  "File read exceeds maximum buffered size (%d bytes); use stream"
                  max_buffered_bulk_read;
              actual = None;
            }
        end
        else begin
          let bytes =
            try Mux.channel_collect channel
            with exn ->
              Mux.channel_reset channel Mux.Reset_code.cancel
                (Some "Read finished");
              raise exn
          in
          Mux.channel_reset channel Mux.Reset_code.cancel (Some "Read finished");
          Ok (info, bytes)
        end
      with
      | Mux.Channel_error _ as error -> Error (mux_fs_error error)
      | Refused | Closed ->
          Error { kind = "failed"; message = "machine is offline"; actual = None })

let bulk_write connection path ~mode bytes =
  match connection.mux with
  | None ->
      Error { kind = "failed"; message = "Link does not support mux bulk"; actual = None }
  | Some mux -> (
      try
        let channel =
          Mux.open_channel mux
            (Mux.Bulk_write { path; mode; initial_credit = 4096 })
        in
        let outcome = ref None in
        let reader =
          Thread.create
            (fun () ->
              outcome :=
                Some
                  (try Ok (Mux.channel_collect channel)
                   with exn -> Error exn))
            ()
        in
        (try
           Mux.channel_send channel bytes;
           Mux.channel_finish channel
         with exn ->
           Mux.channel_reset channel Mux.Reset_code.cancel
             (Some "Write aborted");
           raise exn);
        Thread.join reader;
        match !outcome with
        | Some (Ok reply) -> (
            match Mux.decode_bulk_write_outcome reply with
            | Some (Ok ()) -> Ok ()
            | Some (Error error) ->
                Error
                  {
                    kind =
                      Option.value (string_field error "kind") ~default:"failed";
                    message =
                      Option.value (string_field error "message")
                        ~default:"bulk write failed";
                    actual = string_field error "actual";
                  }
            | None ->
                Error
                  {
                    kind = "failed";
                    message = "Worker returned unreadable bulk-write outcome";
                    actual = None;
                  })
        | Some (Error (Mux.Channel_error _ as error)) ->
            Error (mux_fs_error error)
        | _ ->
            Error { kind = "failed"; message = "bulk write failed"; actual = None }
      with
      | Mux.Channel_error _ as error -> Error (mux_fs_error error)
      | Refused | Closed ->
          Error { kind = "failed"; message = "machine is offline"; actual = None })

let remote_write connection path ~mode bytes =
  if connection.mux <> None && String.length bytes > bulk_threshold then
    bulk_write connection path ~mode bytes
  else
    match
      fs_call connection
        [
          ("call", Json.String mode);
          ("path", Json.String path);
          ("bytes", Json.String (base64_encode bytes));
        ]
    with
    | Ok _ -> Ok ()
    | Error _ as error -> error

(* Remote file read in chunks (handlers/machine.ts fileRead probe +
   readAhead): probe one byte, then read the rest. *)
let remote_read connection path =
  if connection.mux <> None then bulk_read connection path ()
  else
  match fs_read connection path ~range:(0, 1) () with
  | Error _ as error -> error
  | Ok (info, _probe) ->
      let size =
        match Json.find "size" info with
        | Some value -> Option.value (Json.as_int value) ~default:0
        | None -> 0
      in
      let chunk = 4 * 1024 * 1024 in
      let buf = Buffer.create (min size chunk) in
      let rec go offset =
        if offset >= size then Ok (info, Buffer.contents buf)
        else
          match fs_read connection path ~range:(offset, min chunk (size - offset)) () with
          | Error _ as error -> error
          | Ok (_, bytes) ->
              if bytes = "" then Ok (info, Buffer.contents buf)
              else begin
                Buffer.add_string buf bytes;
                go (offset + String.length bytes)
              end
      in
      go 0

let remote_list connection path =
  match fs_list connection path with
  | Error _ as error -> error
  | Ok (Json.Array items) ->
      Ok
        (List.filter_map
           (fun item ->
             match (string_field item "name", string_field item "type") with
             | Some name, Some kind -> Some (name, kind)
             | _ -> None)
           items)
  | Ok _ ->
      Error { kind = "failed"; message = "invalid list result"; actual = None }

(* update RPC (wire.ts): first answer carries state/counts or a
   refusal reason. *)
let remote_update connection ~version ~mode =
  match
    rpc connection (fun req ->
        Json.Object
          ([
             ("type", Json.String "update");
             ("req", Json.Number (string_of_int req));
             ("version", Json.String version);
           ]
          @
          match mode with
          | Some mode -> [ ("mode", Json.String mode) ]
          | None -> []))
  with
  | None -> None
  | Some reply -> Some reply

(* --- WebSocket carrier (handlers/machine.ts upgrade/carrier) --- *)

let ws_guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

let ws_accept_key key = base64_encode (sha1 (key ^ ws_guid))

let is_websocket_upgrade (request : Http_server.request) =
  let contains_ci haystack needle =
    let haystack = String.lowercase_ascii haystack in
    let rec go i =
      i + String.length needle <= String.length haystack
      && (String.sub haystack i (String.length needle) = needle || go (i + 1))
    in
    go 0
  in
  request.method_ = "GET"
  && (match Http_server.header request "upgrade" with
      | Some value -> contains_ci value "websocket"
      | None -> false)
  && (match Http_server.header request "connection" with
      | Some value -> contains_ci value "upgrade"
      | None -> false)
  && Http_server.header request "sec-websocket-key" <> None

type ws_state = {
  fd : Unix.file_descr;
  mask_outgoing : bool;
  mutable buffer : string;
  send_mutex : Mutex.t;
  mutable closed : bool;
}

let ws_fill state =
  let chunk = Bytes.create 65536 in
  match Unix.read state.fd chunk 0 (Bytes.length chunk) with
  | 0 -> false
  | n ->
      state.buffer <- state.buffer ^ Bytes.sub_string chunk 0 n;
      true
  | exception Unix.Unix_error _ -> false

let rec ws_take state count =
  if String.length state.buffer >= count then begin
    let taken = String.sub state.buffer 0 count in
    state.buffer <-
      String.sub state.buffer count (String.length state.buffer - count);
    Some taken
  end
  else if ws_fill state then ws_take state count
  else None

let ws_send_frame state opcode payload =
  Mutex.lock state.send_mutex;
  (try
     let length = String.length payload in
     let header = Buffer.create 14 in
     Buffer.add_char header (Char.chr (0x80 lor opcode));
     let mask_bit = if state.mask_outgoing then 0x80 else 0 in
     if length < 126 then Buffer.add_char header (Char.chr (mask_bit lor length))
     else if length <= 0xffff then begin
       Buffer.add_char header (Char.chr (mask_bit lor 126));
       Buffer.add_char header (Char.chr (length lsr 8));
       Buffer.add_char header (Char.chr (length land 0xff))
     end
     else begin
       Buffer.add_char header (Char.chr (mask_bit lor 127));
       for i = 7 downto 0 do
         Buffer.add_char header (Char.chr ((length lsr (i * 8)) land 0xff))
       done
     end;
     let payload =
       if state.mask_outgoing then begin
         let mask = random_bytes 4 in
         Buffer.add_string header mask;
         String.mapi
           (fun i c -> Char.chr (Char.code c lxor Char.code mask.[i mod 4]))
           payload
       end
       else payload
     in
     Http_server.write_all state.fd (Buffer.contents header ^ payload)
   with exn ->
     Mutex.unlock state.send_mutex;
     raise exn);
  Mutex.unlock state.send_mutex

let ws_close state =
  if not state.closed then begin
    state.closed <- true;
    (try
       ws_send_frame state 8
         (String.make 1 (Char.chr (close_code lsr 8))
          ^ String.make 1 (Char.chr (close_code land 0xff)))
     with _ -> ());
    (try Unix.shutdown state.fd Unix.SHUTDOWN_ALL with _ -> ());
    try Unix.close state.fd with _ -> ()
  end

(* One binary message; text, oversize (> MAX_FRAME) and undersize
   (< MIN_FRAME) messages end the carrier, ping is answered. *)
let rec ws_receive state =
  match ws_take state 2 with
  | None -> None
  | Some head ->
      let fin = Char.code head.[0] land 0x80 <> 0 in
      let opcode = Char.code head.[0] land 0x0f in
      let masked = Char.code head.[1] land 0x80 <> 0 in
      let length_code = Char.code head.[1] land 0x7f in
      let length =
        if length_code < 126 then Some length_code
        else if length_code = 126 then
          match ws_take state 2 with
          | Some bytes ->
              Some ((Char.code bytes.[0] lsl 8) lor Char.code bytes.[1])
          | None -> None
        else
          match ws_take state 8 with
          | Some bytes ->
              let value = ref 0 in
              String.iter
                (fun c -> value := (!value lsl 8) lor Char.code c)
                bytes;
              Some !value
          | None -> None
      in
      (match length with
       | None -> None
       | Some length ->
           if length > max_frame then begin
             ws_close state;
             None
           end
           else
             let mask = if masked then ws_take state 4 else Some "" in
             (match mask with
              | None -> None
              | Some mask -> (
                  match ws_take state length with
                  | None -> None
                  | Some payload ->
                      let payload =
                        if masked then
                          String.mapi
                            (fun i c ->
                              Char.chr
                                (Char.code c lxor Char.code mask.[i mod 4]))
                            payload
                        else payload
                      in
                      if not fin then begin
                        (* Fragmented messages: reassemble continuations. *)
                        match ws_receive state with
                        | Some rest -> Some (payload ^ rest)
                        | None -> None
                      end
                      else
                        match opcode with
                        | 2 ->
                            if length < min_frame then begin
                              ws_close state;
                              None
                            end
                            else Some payload
                        | 9 ->
                            (try ws_send_frame state 10 payload with _ -> ());
                            ws_receive state
                        | 10 -> ws_receive state
                        | _ ->
                            ws_close state;
                            None)))

let ws_carrier state =
  {
    send =
      (fun message ->
        if String.length message > max_frame then raise Refused;
        ws_send_frame state 2 message);
    receive = (fun () -> ws_receive state);
    describe =
      Some (fun () -> Json.Object [ ("type", Json.String "websocket") ]);
  }

let ws_server_carrier fd (request : Http_server.request) =
  match Http_server.header request "sec-websocket-key" with
  | None -> None
  | Some key ->
      let response =
        "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\
         Connection: Upgrade\r\nSec-WebSocket-Accept: "
        ^ ws_accept_key key ^ "\r\n\r\n"
      in
      (try Http_server.write_all fd response with _ -> raise Closed);
      Some
        (ws_carrier
           {
             fd;
             mask_outgoing = false;
             buffer = "";
             send_mutex = Mutex.create ();
             closed = false;
           })

let ws_client_carrier ~host ~port ~path =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_of_string host, port));
  let key = base64_encode (random_bytes 16) in
  let request =
    Printf.sprintf
      "GET %s HTTP/1.1\r\nHost: %s:%d\r\nUpgrade: websocket\r\nConnection: \
       Upgrade\r\nSec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\n\r\n"
      path host port key
  in
  Http_server.write_all fd request;
  let state =
    { fd; mask_outgoing = true; buffer = ""; send_mutex = Mutex.create (); closed = false }
  in
  let rec read_head () =
    let raw = state.buffer in
    let rec find i =
      if i + 4 <= String.length raw && String.sub raw i 4 = "\r\n\r\n" then
        Some i
      else if i < String.length raw then find (i + 1)
      else None
    in
    match find 0 with
    | Some index ->
        let head = String.sub raw 0 index in
        state.buffer <-
          String.sub raw (index + 4) (String.length raw - index - 4);
        head
    | None ->
        if ws_fill state then read_head () else raise Closed
  in
  let head = read_head () in
  let ok =
    let lines = String.split_on_char '\n' head in
    match lines with
    | status :: _ ->
        String.length status >= 12 && String.sub status 9 3 = "101"
    | [] -> false
  in
  if not ok then begin
    Unix.close fd;
    raise Refused
  end;
  ws_carrier state

(* --- worker side (reference for opencode-worker) --- *)

type worker = {
  machine : string;
  carrier : carrier;
  ciphers : ciphers;
  mutable worker_mux : Mux.session option;
  control_inbox : string Queue.t;
  control_mutex : Mutex.t;
  control_condition : Condition.t;
}

let make_worker machine carrier ciphers =
  {
    machine;
    carrier;
    ciphers;
    worker_mux = None;
    control_inbox = Queue.create ();
    control_mutex = Mutex.create ();
    control_condition = Condition.create ();
  }

let worker_connect carrier ~home ~identity ?secret ~hello () =
  let machine, ciphers = dial_handshake carrier ~home ~identity ?secret () in
  write_frames carrier ciphers (Json.to_string hello);
  make_worker machine carrier ciphers

let worker_send worker json =
  match worker.worker_mux with
  | Some mux -> Mux.send_control mux (Json.to_string json)
  | None -> write_frames worker.carrier worker.ciphers (Json.to_string json)

let worker_receive worker =
  let bytes =
    match worker.worker_mux with
    | Some _ ->
        Mutex.lock worker.control_mutex;
        while Queue.is_empty worker.control_inbox do
          Condition.wait worker.control_condition worker.control_mutex
        done;
        let bytes = Queue.take worker.control_inbox in
        Mutex.unlock worker.control_mutex;
        bytes
    | None -> read_frames worker.carrier worker.ciphers
  in
  match Json.parse bytes with Ok json -> json | Error _ -> raise Refused

(* Bulk channel handler against the local filesystem (worker side). *)
let worker_bulk_open incoming =
  let file_info path =
    let stat = Unix.stat path in
    let kind =
      match stat.Unix.st_kind with
      | Unix.S_REG -> "file"
      | Unix.S_DIR -> "directory"
      | Unix.S_LNK -> "symlink"
      | _ -> "other"
    in
    Json.Object
      [
        ("type", Json.String kind);
        ("size", Json.Number (string_of_int stat.Unix.st_size));
        ( "mtimeMs",
          Json.Number (Printf.sprintf "%.0f" (stat.Unix.st_mtime *. 1000.)) );
      ]
  in
  let fs_error kind message =
    Json.Object
      [ ("kind", Json.String kind); ("message", Json.String message) ]
  in
  match incoming.Mux.incoming_open with
  | Mux.Bulk_read { path; range; _ } -> (
      try
        let info = file_info path in
        let size =
          match Json.find "size" info with
          | Some value -> Option.value (Json.as_int value) ~default:0
          | None -> 0
        in
        let offset, length =
          match range with
          | Some (offset, length) -> (offset, length)
          | None -> (0, size)
        in
        let ic = open_in_bin path in
        seek_in ic offset;
        let bytes = Bytes.create length in
        let rec fill offset =
          if offset >= length then offset
          else
            let read = input ic bytes offset (length - offset) in
            if read = 0 then offset else fill (offset + read)
        in
        let read = fill 0 in
        close_in ic;
        match
          incoming.Mux.accept ~initial_credit:0 ~info:(Some info)
        with
        | None -> ()
        | Some channel ->
            (try
               Mux.channel_send channel (Bytes.sub_string bytes 0 read);
               Mux.channel_finish channel
             with _ -> ())
      with
      | Unix.Unix_error (Unix.ENOENT, _, _) ->
          incoming.Mux.reject ~code:Mux.Reset_code.io_error
            ~message:("not found: " ^ path)
            ~fs_error:(Some (fs_error "not_found" ("not found: " ^ path)))
      | Unix.Unix_error (error, _, _) ->
          incoming.Mux.reject ~code:Mux.Reset_code.io_error
            ~message:(Unix.error_message error)
            ~fs_error:(Some (fs_error "failed" (Unix.error_message error)))
      | Sys_error message ->
          incoming.Mux.reject ~code:Mux.Reset_code.io_error ~message
            ~fs_error:(Some (fs_error "failed" message)))
  | Mux.Bulk_write { path; mode; _ } -> (
      match incoming.Mux.accept ~initial_credit:(256 * 1024) ~info:None with
      | None -> ()
      | Some channel -> (
          try
            let body = Mux.channel_collect channel in
            let outcome =
              try
                let oc =
                  open_out_gen
                    ([ Open_wronly; Open_creat; Open_binary ]
                    @ if mode = "append" then [ Open_append ] else [ Open_trunc ])
                    0o644 path
                in
                output_string oc body;
                close_out oc;
                Ok ()
              with Sys_error message -> Error (fs_error "failed" message)
            in
            (try
               Mux.channel_send channel ~msg_end:true
                 (Mux.encode_bulk_write_outcome outcome);
               Mux.channel_finish channel
             with _ -> ())
          with _ -> ()))

(* Worker process table: start/attach/kill/release/stdin (wire.ts). *)
type worker_process = {
  wp_id : string;
  wp_pid : int;
  wp_stdin : Unix.file_descr option;
  wp_output : Buffer.t;
  wp_mutex : Mutex.t;
  mutable wp_attached : bool;
  mutable wp_exit : Json.t option;
}

let worker_processes : (string, worker_process) Hashtbl.t = Hashtbl.create 16
let worker_processes_mutex = Mutex.create ()

let worker_handle_process worker json =
  let send = worker_send worker in
  match (string_field json "type", string_field json "id") with
  | Some "start", Some id -> (
      let argv =
        match Json.find "argv" json with
        | Some (Json.Array items) ->
            List.filter_map
              (function Json.String s -> Some s | _ -> None)
              items
        | _ -> []
      in
      let cwd = Option.value (string_field json "cwd") ~default:"/" in
      let want_stdin =
        match Json.find "stdin" json with
        | Some (Json.Bool value) -> value
        | _ -> false
      in
      let output_file = string_field json "outputFile" in
      try
        let stdin_read, stdin_write =
          if want_stdin then Unix.pipe () else (Unix.stdin, Unix.stdin)
        in
        let stdout_read, stdout_write = Unix.pipe () in
        let stderr_read, stderr_write = Unix.pipe () in
        let env =
          let base = Unix.environment () in
          match Json.find "env" json with
          | Some (Json.Object fields) ->
              Array.append base
                (Array.of_list
                   (List.filter_map
                      (fun (key, value) ->
                        match value with
                        | Json.String value -> Some (key ^ "=" ^ value)
                        | _ -> None)
                      fields))
          | _ -> base
        in
        let pid =
          match argv with
          | [] -> raise (Sys_error "empty argv")
          | program :: _ ->
              let previous = Sys.getcwd () in
              Sys.chdir cwd;
              let pid =
                try
                  Unix.create_process_env program (Array.of_list argv) env
                    stdin_read stdout_write stderr_write
                with exn ->
                  Sys.chdir previous;
                  raise exn
              in
              Sys.chdir previous;
              pid
        in
        if want_stdin then Unix.close stdin_read;
        Unix.close stdout_write;
        Unix.close stderr_write;
        let process =
          {
            wp_id = id;
            wp_pid = pid;
            wp_stdin = (if want_stdin then Some stdin_write else None);
            wp_output = Buffer.create 4096;
            wp_mutex = Mutex.create ();
            wp_attached = true;
            wp_exit = None;
          }
        in
        Mutex.lock worker_processes_mutex;
        Hashtbl.replace worker_processes id process;
        Mutex.unlock worker_processes_mutex;
        send
          (Json.Object
             [
               ("type", Json.String "started");
               ("id", Json.String id);
               ("pid", Json.Number (string_of_int pid));
             ]);
        let pump fd stream =
          let chunk = Bytes.create 65536 in
          let rec go () =
            match Unix.read fd chunk 0 (Bytes.length chunk) with
            | 0 -> ()
            | n ->
                let data = Bytes.sub_string chunk 0 n in
                Mutex.lock process.wp_mutex;
                let offset = Buffer.length process.wp_output in
                Buffer.add_string process.wp_output data;
                let attached = process.wp_attached in
                Mutex.unlock process.wp_mutex;
                (match output_file with
                 | Some path ->
                     let oc =
                       open_out_gen
                         [ Open_wronly; Open_creat; Open_append; Open_binary ]
                         0o644 path
                     in
                     output_string oc data;
                     close_out oc
                 | None -> ());
                if attached then
                  (try
                     send
                       (Json.Object
                          [
                            ("type", Json.String "output");
                            ("id", Json.String id);
                            ("offset", Json.Number (string_of_int offset));
                            ("stream", Json.String stream);
                            ("data", Json.String (base64_encode data));
                          ])
                   with _ -> ());
                go ()
            | exception Unix.Unix_error _ -> ()
          in
          go ();
          (try Unix.close fd with _ -> ())
        in
        let out_thread = Thread.create (fun () -> pump stdout_read "stdout") () in
        let err_thread = Thread.create (fun () -> pump stderr_read "stderr") () in
        ignore
          (Thread.create
             (fun () ->
               let _, status = Unix.waitpid [] pid in
               Thread.join out_thread;
               Thread.join err_thread;
               Mutex.lock process.wp_mutex;
               let bytes = Buffer.length process.wp_output in
               let exit =
                 Json.Object
                   ([
                      ("type", Json.String "exit");
                      ("id", Json.String id);
                      ("bytes", Json.Number (string_of_int bytes));
                    ]
                   @
                   match status with
                   | Unix.WEXITED code ->
                       [ ("code", Json.Number (string_of_int code)) ]
                   | Unix.WSIGNALED signal ->
                       [
                         ("code", Json.Null);
                         ( "signal",
                           Json.String
                             (if signal = Sys.sigkill then "SIGKILL"
                              else if signal = Sys.sigterm then "SIGTERM"
                              else if signal = Sys.sigint then "SIGINT"
                              else Printf.sprintf "SIG%d" signal) );
                       ]
                   | Unix.WSTOPPED _ -> [ ("code", Json.Number "0") ])
               in
               process.wp_exit <- Some exit;
               let attached = process.wp_attached in
               Mutex.unlock process.wp_mutex;
               if attached then (try send exit with _ -> ()))
             ());
        true
      with
      | Unix.Unix_error (error, _, _) ->
          send
            (Json.Object
               [
                 ("type", Json.String "failed");
                 ("id", Json.String id);
                 ("request", Json.String "start");
                 ("message", Json.String (Unix.error_message error));
               ]);
          true
      | Sys_error message ->
          send
            (Json.Object
               [
                 ("type", Json.String "failed");
                 ("id", Json.String id);
                 ("request", Json.String "start");
                 ("message", Json.String message);
               ]);
          true)
  | Some "attach", Some id ->
      Mutex.lock worker_processes_mutex;
      let process = Hashtbl.find_opt worker_processes id in
      Mutex.unlock worker_processes_mutex;
      (match process with
       | None ->
           send
             (Json.Object
                [
                  ("type", Json.String "failed");
                  ("id", Json.String id);
                  ("request", Json.String "attach");
                  ("message", Json.String "unknown process");
                ])
       | Some process ->
           let from = Option.value (int_field json "from") ~default:0 in
           Mutex.lock process.wp_mutex;
           process.wp_attached <- true;
           let output = Buffer.contents process.wp_output in
           let exit = process.wp_exit in
           Mutex.unlock process.wp_mutex;
           if from < String.length output then
             send
               (Json.Object
                  [
                    ("type", Json.String "output");
                    ("id", Json.String id);
                    ("offset", Json.Number (string_of_int from));
                    ("stream", Json.String "stdout");
                    ( "data",
                      Json.String
                        (base64_encode
                           (String.sub output from
                              (String.length output - from))) );
                  ]);
           (match exit with Some exit -> send exit | None -> ()));
      true
  | Some "kill", Some id ->
      Mutex.lock worker_processes_mutex;
      let process = Hashtbl.find_opt worker_processes id in
      Mutex.unlock worker_processes_mutex;
      (match process with
       | None ->
           send
             (Json.Object
                [
                  ("type", Json.String "failed");
                  ("id", Json.String id);
                  ("request", Json.String "kill");
                  ("message", Json.String "unknown process");
                ])
       | Some process ->
           let signal =
             match string_field json "signal" with
             | Some "SIGKILL" -> Sys.sigkill
             | Some "SIGINT" -> Sys.sigint
             | _ -> Sys.sigterm
           in
           (try Unix.kill process.wp_pid signal with _ -> ()));
      true
  | Some "release", Some id ->
      Mutex.lock worker_processes_mutex;
      Hashtbl.remove worker_processes id;
      Mutex.unlock worker_processes_mutex;
      true
  | Some "stdin", Some id ->
      let req = Json.find "req" json in
      Mutex.lock worker_processes_mutex;
      let process = Hashtbl.find_opt worker_processes id in
      Mutex.unlock worker_processes_mutex;
      let reply ok message =
        send
          (Json.Object
             (([ ("type", Json.String "stdin"); ("id", Json.String id) ]
              @ (match req with Some req -> [ ("req", req) ] | None -> []))
             @ [ ("ok", Json.Bool ok) ]
             @
             match message with
             | Some message -> [ ("message", Json.String message) ]
             | None -> []))
      in
      (match process with
       | Some { wp_stdin = Some fd; _ } -> (
           try
             (match Json.find "data" json with
              | Some (Json.String encoded) ->
                  let bytes =
                    Option.value (base64_decode encoded) ~default:""
                  in
                  if String.length bytes > 64 * 1024 then
                    raise (Sys_error "stdin write too large");
                  ignore
                    (Unix.write fd (Bytes.of_string bytes) 0
                       (String.length bytes))
              | _ -> (try Unix.close fd with _ -> ()));
             reply true None
           with
           | Unix.Unix_error (error, _, _) ->
               reply false (Some (Unix.error_message error))
           | Sys_error message -> reply false (Some message))
       | _ -> reply false (Some "stdin not open"));
      true
  | _ -> false

(* Serves fs calls from the home against the local filesystem until
   the link ends; other messages go to [on_message]. *)
(* A worker with a peer transport (Iroh) answers PeerCalls itself;
   without one the replies below stand. The hook receives the call
   and may return its peer reply. *)
let worker_peer_hook : (Json.t -> Json.t option) ref = ref (fun _ -> None)

let worker_serve_fs worker ~on_message =
  let file_info path =
    let stat = Unix.stat path in
    let kind =
      match stat.Unix.st_kind with
      | Unix.S_REG -> "file"
      | Unix.S_DIR -> "directory"
      | Unix.S_LNK -> "symlink"
      | _ -> "other"
    in
    Json.Object
      [
        ("type", Json.String kind);
        ("size", Json.Number (string_of_int stat.Unix.st_size));
        ( "mtimeMs",
          Json.Number
            (Printf.sprintf "%.0f" (stat.Unix.st_mtime *. 1000.)) );
      ]
  in
  let fs_error kind message =
    Json.Object
      [ ("kind", Json.String kind); ("message", Json.String message) ]
  in
  let handle_fs json =
    let req = Json.find "req" json in
    let reply ok fields =
      Json.Object
        (( "type", Json.String "fs")
         :: (match req with Some req -> [ ("req", req) ] | None -> [])
         @ ("ok", Json.Bool ok) :: fields)
    in
    let path = Option.value (string_field json "path") ~default:"" in
    try
      match string_field json "call" with
      | Some "stat" -> reply true [ ("result", file_info path) ]
      | Some "list" ->
          let names = Sys.readdir path in
          Array.sort String.compare names;
          let items =
            Array.to_list names
            |> List.map (fun name ->
                   let kind =
                     try
                       match (Unix.lstat (Filename.concat path name)).Unix.st_kind with
                       | Unix.S_REG -> "file"
                       | Unix.S_DIR -> "directory"
                       | Unix.S_LNK -> "symlink"
                       | _ -> "other"
                     with _ -> "other"
                   in
                   Json.Object
                     [ ("name", Json.String name); ("type", Json.String kind) ])
          in
          reply true [ ("result", Json.Array items) ]
      | Some "read" ->
          let info = file_info path in
          let size =
            match Json.find "size" info with
            | Some value -> Option.value (Json.as_int value) ~default:0
            | None -> 0
          in
          let offset, length =
            match Json.find "range" json with
            | Some range ->
                ( Option.value
                    (match Json.find "offset" range with
                     | Some v -> Json.as_int v
                     | None -> None)
                    ~default:0,
                  Option.value
                    (match Json.find "length" range with
                     | Some v -> Json.as_int v
                     | None -> None)
                    ~default:size )
            | None -> (0, size)
          in
          let ic = open_in_bin path in
          seek_in ic offset;
          let bytes = Bytes.create length in
          let read = input ic bytes 0 length in
          close_in ic;
          reply true
            [
              ( "result",
                Json.Object
                  [
                    ("info", info);
                    ( "bytes",
                      Json.String
                        (base64_encode (Bytes.sub_string bytes 0 read)) );
                  ] );
            ]
      | Some "write" | Some "append" ->
          let bytes =
            match Json.find "bytes" json with
            | Some (Json.String encoded) ->
                Option.value (base64_decode encoded) ~default:""
            | _ -> ""
          in
          let oc =
            open_out_gen
              ([ Open_wronly; Open_creat; Open_binary ]
               @ (if string_field json "call" = Some "append" then [ Open_append ]
                  else [ Open_trunc ]))
              0o644 path
          in
          output_string oc bytes;
          close_out oc;
          reply true [ ("result", Json.Null) ]
      | Some "remove" ->
          (try Unix.unlink path with _ -> Unix.rmdir path);
          reply true [ ("result", Json.Null) ]
      | Some "mkdir" ->
          Unix.mkdir path 0o755;
          reply true [ ("result", Json.Null) ]
      | Some "move" ->
          let from = Option.value (string_field json "from") ~default:"" in
          let to_ = Option.value (string_field json "to") ~default:"" in
          Unix.rename from to_;
          reply true [ ("result", Json.Null) ]
      | _ -> reply false [ ("error", fs_error "failed" "unknown fs call") ]
    with
    | Unix.Unix_error (Unix.ENOENT, _, _) ->
        reply false [ ("error", fs_error "not_found" ("not found: " ^ path)) ]
    | Unix.Unix_error (error, _, _) ->
        reply false [ ("error", fs_error "failed" (Unix.error_message error)) ]
    | Sys_error message ->
        reply false [ ("error", fs_error "failed" message) ]
  in
  try
    while true do
      let json = worker_receive worker in
      if worker_handle_process worker json then ()
      else if string_field json "type" = Some "fs" then
        worker_send worker (handle_fs json)
      else if
        match string_field json "type" with
        | Some
            ("peer-accept" | "peer-connect" | "peer-receive" | "peer-send"
            | "peer-allow" | "peer-forward" | "peer-revoke" | "peer-close") ->
            true
        | _ -> false
      then begin
        (* This worker has no Iroh binding, so peer links cannot come
           up (iroh.ts); revoking a grant and closing a link still
           answer, and a close is reported back (wire.ts). *)
        let req = Json.find "req" json in
        let reply ok message =
          Json.Object
            (( "type", Json.String "peer")
             :: (match req with Some req -> [ ("req", req) ] | None -> [])
             @ [ ("ok", Json.Bool ok) ]
             @
             match message with
             | Some message -> [ ("message", Json.String message) ]
             | None -> [])
        in
        match !worker_peer_hook json with
        | Some peer_reply -> worker_send worker peer_reply
        | None -> (
            match string_field json "type" with
            | Some "peer-revoke" -> worker_send worker (reply true None)
        | Some "peer-close" ->
            worker_send worker (reply true None);
            (match string_field json "link" with
             | Some link ->
                 worker_send worker
                   (Json.Object
                      [
                        ("type", Json.String "peer-closed");
                        ("link", Json.String link);
                      ])
             | None -> ())
            | _ ->
                worker_send worker
                  (reply false (Some "no Iroh build for this platform")))
      end
      else on_message json
    done
  with Closed | Refused -> ()

(* Worker protocol 4: hello in wire-v3 framing, first frame back must
   be mux SETTINGS, then a worker-role mux session (link.ts
   connectMux). *)
let worker_connect_mux carrier ~home ~identity ?secret ~hello () =
  let machine, ciphers = dial_handshake carrier ~home ~identity ?secret () in
  write_frames carrier ciphers (Json.to_string hello);
  let first =
    match carrier.receive () with
    | None -> raise Refused
    | Some ciphertext -> (
        match cipher_decrypt ciphers ciphertext with
        | Ok plaintext -> plaintext
        | Error _ -> raise Refused)
  in
  if not (Mux.is_mux_frame first) then raise Refused;
  let settings =
    match Mux.decode_frame first with
    | Ok (Mux.Settings settings) -> settings
    | _ -> raise Refused
  in
  let worker = make_worker machine carrier ciphers in
  let mux =
    Mux.open_session carrier ciphers ~role:Mux.Worker
      ~initial_state:
        {
          Mux.cs = settings.Mux.control_credit;
          cr = Mux.default_budgets.control;
          cc = 0;
          cw = Mux.default_budgets.control;
          nc = 2;
          lr = 0;
          mb =
            Option.value settings.Mux.max_bulk_payload
              ~default:Mux.max_payload;
          ps = true;
        }
      ~on_control:(fun bytes ->
        Mutex.lock worker.control_mutex;
        Queue.add bytes worker.control_inbox;
        Condition.signal worker.control_condition;
        Mutex.unlock worker.control_mutex)
      ~on_open:worker_bulk_open ()
  in
  worker.worker_mux <- Some mux;
  worker
