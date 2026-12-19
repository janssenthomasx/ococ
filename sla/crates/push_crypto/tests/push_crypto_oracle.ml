(* Oracle for push_crypto.

   Provider_bedrock below is lib/provider_bedrock.ml lines
   47-186 (sha256_raw, hex_of_raw, sha256_hex, hmac_sha256)
   verbatim. Machine_link is assembled from lib/machine_link.ml
   segments verbatim (random_bytes 24-33, base64_encode 79-101,
   run_openssl 194-232 with Http_server.write_all inlined,
   with_temp_file 233-241, hex_bytes 242-249, AES-256-GCM
   319-531) and base64_decode from lib/http_server.ml 558-585
   (Machine_link.base64_decode delegates to it). Push_crypto is
   lib/push_crypto.ml verbatim. *)
module Provider_bedrock = struct
let sha256_raw text =
  let k =
    [|
      0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl;
      0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l; 0xd807aa98l; 0x12835b01l;
      0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l;
      0xc19bf174l; 0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl;
      0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal; 0x983e5152l;
      0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l;
      0x06ca6351l; 0x14292967l; 0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl;
      0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
      0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l;
      0xd6990624l; 0xf40e3585l; 0x106aa070l; 0x19a4c116l; 0x1e376c08l;
      0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl;
      0x682e6ff3l; 0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l;
      0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
    |]
  in
  let h =
    [|
      0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al; 0x510e527fl;
      0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l;
    |]
  in
  let rotr x n =
    Int32.logor (Int32.shift_right_logical x n) (Int32.shift_left x (32 - n))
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
  let w = Array.make 64 0l in
  for block = 0 to padded_length / 64 - 1 do
    for i = 0 to 15 do
      let o = (block * 64) + (i * 4) in
      w.(i) <-
        Int32.logor
          (Int32.shift_left (Int32.of_int (Char.code (Bytes.get padded o))) 24)
          (Int32.logor
             (Int32.shift_left
                (Int32.of_int (Char.code (Bytes.get padded (o + 1))))
                16)
             (Int32.logor
                (Int32.shift_left
                   (Int32.of_int (Char.code (Bytes.get padded (o + 2))))
                   8)
                (Int32.of_int (Char.code (Bytes.get padded (o + 3))))))
    done;
    for i = 16 to 63 do
      let s0 =
        Int32.logxor (rotr w.(i - 15) 7)
          (Int32.logxor (rotr w.(i - 15) 18)
             (Int32.shift_right_logical w.(i - 15) 3))
      in
      let s1 =
        Int32.logxor (rotr w.(i - 2) 17)
          (Int32.logxor (rotr w.(i - 2) 19)
             (Int32.shift_right_logical w.(i - 2) 10))
      in
      w.(i) <-
        Int32.add
          (Int32.add w.(i - 16) s0)
          (Int32.add w.(i - 7) s1)
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
    let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for i = 0 to 63 do
      let s1 = Int32.logxor (rotr !e 6) (Int32.logxor (rotr !e 11) (rotr !e 25)) in
      let ch =
        Int32.logxor (Int32.logand !e !f)
          (Int32.logand (Int32.lognot !e) !g)
      in
      let t1 =
        Int32.add !hh
          (Int32.add s1 (Int32.add ch (Int32.add k.(i) w.(i))))
      in
      let s0 = Int32.logxor (rotr !a 2) (Int32.logxor (rotr !a 13) (rotr !a 22)) in
      let maj =
        Int32.logxor (Int32.logand !a !b)
          (Int32.logxor (Int32.logand !a !c) (Int32.logand !b !c))
      in
      let t2 = Int32.add s0 maj in
      hh := !g;
      g := !f;
      f := !e;
      e := Int32.add !d t1;
      d := !c;
      c := !b;
      b := !a;
      a := Int32.add t1 t2
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e;
    h.(5) <- Int32.add h.(5) !f;
    h.(6) <- Int32.add h.(6) !g;
    h.(7) <- Int32.add h.(7) !hh
  done;
  let out = Bytes.create 32 in
  Array.iteri
    (fun i word ->
      for j = 0 to 3 do
        Bytes.set out
          ((i * 4) + j)
          (Char.chr
             (Int32.to_int
                (Int32.logand
                   (Int32.shift_right_logical word ((3 - j) * 8))
                   0xffl)))
      done)
    h;
  Bytes.to_string out

let hex_of_raw raw =
  let buf = Buffer.create (String.length raw * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) raw;
  Buffer.contents buf

let sha256_hex text = hex_of_raw (sha256_raw text)

let hmac_sha256 ~key message =
  let key = if String.length key > 64 then sha256_raw key else key in
  let key =
    key ^ String.make (64 - String.length key) '\000'
  in
  let xor_with byte =
    String.map (fun c -> Char.chr (Char.code c lxor byte)) key
  in
  sha256_raw (xor_with 0x5c ^ sha256_raw (xor_with 0x36 ^ message))
end

module Machine_link = struct
let random_bytes count =
  let fd = Unix.openfile "/dev/urandom" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
  let bytes = Bytes.create count in
  let rec fill offset =
    if offset < count then
      fill (offset + Unix.read fd bytes offset (count - offset))
  in
  fill 0;
  Unix.close fd;
  Bytes.to_string bytes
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
let base64_decode s =
  let table =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let value c =
    match String.index_opt table c with Some i -> i | None -> -1
  in
  let clean =
    String.to_seq s
    |> Seq.filter (fun c -> c <> '=' && c <> '\n' && c <> '\r' && c <> ' ')
    |> String.of_seq
  in
  let buf = Buffer.create (String.length clean * 3 / 4 + 3) in
  let rec go i acc bits =
    if i >= String.length clean then Some (Buffer.contents buf)
    else
      let v = value clean.[i] in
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

let write_all fd text =
  let rec go offset =
    if offset < String.length text then
      go (offset + Unix.write_substring fd text offset (String.length text - offset))
  in
  go 0
let run_openssl args ~stdin =
  let in_r, in_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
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
      (try write_all in_w stdin with _ -> ());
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
  lazy
    (let inverse =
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
      x lxor rotl x 1 lxor rotl x 2 lxor rotl x 3 lxor rotl x 4 lxor 0x63))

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
    ((Lazy.force aes_sbox).((word lsr 24) land 0xff) lsl 24)
    lor ((Lazy.force aes_sbox).((word lsr 16) land 0xff) lsl 16)
    lor ((Lazy.force aes_sbox).((word lsr 8) land 0xff) lsl 8)
    lor (Lazy.force aes_sbox).(word land 0xff)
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
      state.(i) <- (Lazy.force aes_sbox).(state.(i))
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

let constant_time_equal a b =
  String.length a = String.length b
  &&
  let diff = ref 0 in
  String.iteri (fun i c -> diff := !diff lor (Char.code c lxor Char.code b.[i])) a;
  !diff = 0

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
end

module Push_crypto = struct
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

end

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let hex s = Provider_bedrock.hex_of_raw s
let opt_hex = function Some s -> hex s | None -> "-"
let opt_esc = function Some s -> esc s | None -> "-"
let bool_s b = if b then "true" else "false"

let () =
  let sha_case text tag =
    Printf.printf "sha256[%s]=%s\n" tag (hex (Provider_bedrock.sha256_raw text))
  in
  sha_case "" "empty";
  sha_case "abc" "abc";
  sha_case (String.make 55 'a') "55";
  sha_case (String.make 56 'a') "56";
  sha_case (String.make 64 'a') "64";
  sha_case (String.make 1000 'z') "1000";
  sha_case "\x00\xff\x01binary" "binary";
  let hmac_case key msg tag =
    Printf.printf "hmac[%s]=%s\n" tag
      (hex (Provider_bedrock.hmac_sha256 ~key msg))
  in
  hmac_case "" "" "empty";
  hmac_case "key" "The quick brown fox jumps over the lazy dog" "fox";
  hmac_case (String.make 64 'k') "msg" "key64";
  hmac_case (String.make 65 'k') "msg" "key65";
  hmac_case (String.make 200 'k') (String.make 300 'm') "long";
  let hkdf_case ikm salt info len tag =
    Printf.printf "hkdf[%s]=%s\n" tag
      (hex (Push_crypto.hkdf_sha256 ~ikm ~salt ~info len))
  in
  hkdf_case "ikm" "salt" "info" 32 "32";
  hkdf_case "ikm" "salt" "info" 0 "0";
  hkdf_case "ikm" "salt" "info" 1 "1";
  hkdf_case "ikm" "salt" "info" 64 "64";
  hkdf_case "" "" "" 42 "empty";
  hkdf_case (String.make 32 '\x0b') "device-123" Push_crypto.context 32 "ctx";
  let b64e_case text tag =
    Printf.printf "b64e[%s]=%s\n" tag (esc (Machine_link.base64_encode text))
  in
  b64e_case "" "empty";
  b64e_case "f" "1";
  b64e_case "fo" "2";
  b64e_case "foo" "3";
  b64e_case "foob" "4";
  b64e_case "\x00\xff\xfe" "binary";
  b64e_case (String.make 65 '\x04') "65";
  let b64d_case text tag =
    Printf.printf "b64d[%s]=%s\n" tag (opt_hex (Machine_link.base64_decode text))
  in
  b64d_case "" "empty";
  b64d_case "Zg==" "f";
  b64d_case "Zm8=" "fo";
  b64d_case "Zm9v" "foo";
  b64d_case "Zm9vYg==" "foob";
  b64d_case "Zm9v Yg==\n" "spaces";
  b64d_case "Zm9v!" "invalid";
  b64d_case "Z" "single";
  b64d_case "====" "pads";
  b64d_case "Zh==" "noncanon";
  Printf.printf "hexbytes=%s\n"
    (hex (Machine_link.hex_bytes "3059301306072a8648ce3d020106082a8648ce3d030107034200"));
  Printf.printf "hexbytes_odd=%s\n" (hex (Machine_link.hex_bytes "abc"));
  Printf.printf "spki=%s\n" (hex Push_crypto.p256_spki);
  Printf.printf "context=%s\n" (esc Push_crypto.context);
  let key = String.init 32 (fun i -> Char.chr i) in
  let nonce = String.init 12 (fun i -> Char.chr (i * 7)) in
  let gcm_case plaintext ad tag =
    let ct = Machine_link.aes_gcm_encrypt ~key ~nonce ~ad plaintext in
    Printf.printf "gcm[%s]=%s\n" tag (hex ct);
    Printf.printf "gcm_open[%s]=%s\n" tag
      (opt_esc (Machine_link.aes_gcm_decrypt ~key ~nonce ~ad ct))
  in
  gcm_case "" "" "empty";
  gcm_case "hello" "ad" "hello";
  gcm_case (String.make 100 'p') "ctx:id" "100";
  gcm_case (String.make 16 'x') "" "16";
  gcm_case (String.make 17 'x') "a" "17";
  let ct = Machine_link.aes_gcm_encrypt ~key ~nonce ~ad:"ad" "secret-text" in
  let tampered =
    let b = Bytes.of_string ct in
    Bytes.set b 0 (Char.chr (Char.code (Bytes.get b 0) lxor 1));
    Bytes.to_string b
  in
  Printf.printf "gcm_tampered=%s\n"
    (opt_esc (Machine_link.aes_gcm_decrypt ~key ~nonce ~ad:"ad" tampered));
  Printf.printf "gcm_wrong_ad=%s\n"
    (opt_esc (Machine_link.aes_gcm_decrypt ~key ~nonce ~ad:"other" ct));
  Printf.printf "gcm_short=%s\n"
    (opt_esc (Machine_link.aes_gcm_decrypt ~key ~nonce ~ad:"ad" "short"));
  let secret = Machine_link.base64_encode key in
  let seal_case plaintext tag =
    let sealed =
      Push_crypto.seal ~nonce ~secret ~id:"device-1" plaintext
    in
    Printf.printf "seal[%s]=%s\n" tag (opt_esc sealed);
    Printf.printf "seal_open[%s]=%s\n" tag
      (opt_esc
         (match sealed with
          | Some s -> Push_crypto.open_sealed ~secret ~id:"device-1" s
          | None -> None))
  in
  seal_case "hello phone" "hello";
  seal_case "" "empty";
  seal_case (String.make 200 'n') "200";
  Printf.printf "seal_bad_secret=%s\n"
    (opt_esc (Push_crypto.seal ~nonce ~secret:"AAAA" ~id:"d" "x"));
  Printf.printf "seal_bad_b64=%s\n"
    (opt_esc (Push_crypto.seal ~nonce ~secret:"!!!" ~id:"d" "x"));
  Printf.printf "open_bad=%s\n"
    (opt_esc (Push_crypto.open_sealed ~secret ~id:"device-1" "AAAA"));
  Printf.printf "open_wrong_id=%s\n"
    (opt_esc
       (match Push_crypto.seal ~nonce ~secret ~id:"device-1" "hi" with
        | Some s -> Push_crypto.open_sealed ~secret ~id:"device-2" s
        | None -> None));
  let agree_case phone_key tag =
    Printf.printf "agree[%s]=%s\n" tag
      (match Push_crypto.agree ~phone_key ~id:"device-1" with
       | Some a ->
           let sk = Machine_link.base64_decode a.Push_crypto.server_key in
           let sec = Machine_link.base64_decode a.Push_crypto.secret in
           Printf.sprintf "some sk=%s sec=%s"
             (match sk with
              | Some s ->
                  Printf.sprintf "%d:%02x" (String.length s) (Char.code s.[0])
              | None -> "bad")
             (match sec with
              | Some s -> string_of_int (String.length s)
              | None -> "bad")
       | None -> "none")
  in
  agree_case "!!!" "bad-b64";
  agree_case (Machine_link.base64_encode "short") "short";
  agree_case
    (Machine_link.base64_encode (String.make 65 '\x05'))
    "bad-prefix";
  agree_case
    (Machine_link.base64_encode (String.make 64 '\x04'))
    "len64";
  (* A real phone keypair via openssl: agree must succeed;
     the derived secret is written to $FIXDIR/agree_secret.txt
     so the SLA side can seal/open with it (EC itself is a
     host stub on the SLA side, GAPS.md G40). *)
  (match
     Machine_link.run_openssl
       [ "genpkey"; "-algorithm"; "EC"; "-pkeyopt";
         "ec_paramgen_curve:prime256v1"; "-outform"; "DER" ]
       ~stdin:""
   with
   | None -> Printf.printf "agree[valid]=openssl-missing\n"
   | Some der ->
       Machine_link.with_temp_file der (fun path ->
           match
             Machine_link.run_openssl
               [ "pkey"; "-inform"; "DER"; "-in"; path; "-pubout";
                 "-outform"; "DER" ]
               ~stdin:""
           with
           | Some spki
             when String.length spki = String.length Push_crypto.p256_spki + 65 ->
               let point =
                 String.sub spki (String.length Push_crypto.p256_spki) 65
               in
               let phone_key = Machine_link.base64_encode point in
               let oc =
                 open_out_bin
                   (Filename.concat (Sys.getenv "FIXDIR") "phone_key.txt")
               in
               output_string oc phone_key;
               close_out oc;
               (match Push_crypto.agree ~phone_key ~id:"device-9" with
                | Some a ->
                    let sk_ok =
                      match Machine_link.base64_decode a.Push_crypto.server_key with
                      | Some s -> String.length s = 65 && s.[0] = '\x04'
                      | None -> false
                    in
                    let sec_ok =
                      match Machine_link.base64_decode a.Push_crypto.secret with
                      | Some s -> String.length s = 32
                      | None -> false
                    in
                    Printf.printf "agree[valid]=%s\n"
                      (if sk_ok && sec_ok then "validated" else "bad-shape");
                    let oc =
                      open_out_bin
                        (Filename.concat (Sys.getenv "FIXDIR")
                           "agree_secret.txt")
                    in
                    output_string oc a.Push_crypto.secret;
                    close_out oc;
                    Printf.printf "agree_seal=%s\n"
                      (opt_esc
                         (match
                            Push_crypto.seal ~nonce
                              ~secret:a.Push_crypto.secret ~id:"device-9"
                              "push-payload"
                          with
                          | Some s ->
                              Push_crypto.open_sealed
                                ~secret:a.Push_crypto.secret ~id:"device-9" s
                          | None -> None))
                | None -> Printf.printf "agree[valid]=none\n")
           | _ -> Printf.printf "agree[valid]=openssl-failed\n"))
