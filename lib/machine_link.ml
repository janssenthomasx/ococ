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
}

let make_ciphers ?(interval = rekey_interval) ?(sent = 0) ?(received = 0) transport =
  {
    transport;
    interval;
    sent;
    received;
    send_mutex = Mutex.create ();
    receive_mutex = Mutex.create ();
  }

let cipher_encrypt ciphers plaintext =
  match Noise.transport_encrypt ciphers.transport plaintext with
  | Ok ciphertext ->
      ciphers.sent <- ciphers.sent + 1;
      if ciphers.sent mod ciphers.interval = 0 then
        Noise.transport_rekey_send ciphers.transport;
      Ok ciphertext
  | Error _ as error -> error

let cipher_decrypt ciphers ciphertext =
  match Noise.transport_decrypt ciphers.transport ciphertext with
  | Ok plaintext ->
      ciphers.received <- ciphers.received + 1;
      if ciphers.received mod ciphers.interval = 0 then
        Noise.transport_rekey_receive ciphers.transport;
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
}

type machine_entry = {
  name : string;
  mutable key : string option;
  mutable invitation : (string * int * bool) option;
  (* secret hash (base64url sha256), expires ms, replace *)
  mutable connection : connection option;
  mutable refused : refusal option;
}

type registry = {
  identity : identity;
  machines : (string, machine_entry) Hashtbl.t;
  mutex : Mutex.t;
  db : Sqlite_store.t option ref;
}

let make_registry identity =
  {
    identity;
    machines = Hashtbl.create 16;
    mutex = Mutex.create ();
    db = ref None;
  }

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
  write_frames connection.carrier connection.ciphers (Json.to_string json)

let dispatch_message connection json =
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
  (match waiter with
   | Some (slot, condition) ->
       slot := Some json;
       Condition.signal condition
   | None -> Queue.add json connection.inbox);
  Mutex.unlock connection.pending_mutex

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
  connection.alive <- false;
  Mutex.lock connection.pending_mutex;
  Hashtbl.iter (fun _ (_, condition) -> Condition.signal condition) connection.pending;
  Mutex.unlock connection.pending_mutex;
  Mutex.lock registry.mutex;
  (match Hashtbl.find_opt registry.machines connection.machine with
   | Some entry ->
       if entry.connection = Some connection then entry.connection <- None
   | None -> ());
  Mutex.unlock registry.mutex

(* Full home-side serve: handshake + hello within the deadline, then
   register the connection and start its reader. Protocol-mismatch
   hellos get the hello-refused hint before refusal (link.ts). *)
let serve registry carrier =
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
           (try write_frames carrier ciphers (Json.to_string hint) with _ -> ())
       | Protocol_error -> ());
      raise Refused
  | Ok hello ->
      if hello.protocol = 4 then
        (* mux-v1 framing is not spoken here; refuse rather than
           misread the stream. Protocol 3 workers are served. *)
        raise Refused;
      let connection =
        {
          machine;
          key;
          hello;
          carrier;
          ciphers;
          alive = true;
          pending = Hashtbl.create 16;
          pending_mutex = Mutex.create ();
          next_req = 0;
          inbox = Queue.create ();
        }
      in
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
      ignore (Thread.create (reader_loop registry) connection);
      connection

let connection_of registry name =
  match entry_of registry name with
  | Some { connection = Some connection; _ } when connection.alive ->
      Some connection
  | _ -> None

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

(* Remote file read in chunks (handlers/machine.ts fileRead probe +
   readAhead): probe one byte, then read the rest. *)
let remote_read connection path =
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
}

let worker_connect carrier ~home ~identity ?secret ~hello () =
  let machine, ciphers = dial_handshake carrier ~home ~identity ?secret () in
  write_frames carrier ciphers (Json.to_string hello);
  { machine; carrier; ciphers }

let worker_send worker json =
  write_frames worker.carrier worker.ciphers (Json.to_string json)

let worker_receive worker =
  let bytes = read_frames worker.carrier worker.ciphers in
  match Json.parse bytes with Ok json -> json | Error _ -> raise Refused

(* Serves fs calls from the home against the local filesystem until
   the link ends; other messages go to [on_message]. *)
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
      if string_field json "type" = Some "fs" then
        worker_send worker (handle_fs json)
      else on_message json
    done
  with Closed | Refused -> ()
