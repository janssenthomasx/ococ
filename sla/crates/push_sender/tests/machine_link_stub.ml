(* Machine_link: lib/machine_link.ml segments verbatim (base64,
   run_openssl, with_temp_file, hex_bytes, AES-256-GCM) plus
   Http_server.base64_decode, via
   sla/crates/push_crypto/tests/push_crypto_oracle.ml lines
   156-496; random_bytes pinned to zero bytes (G189). *)
(* Differential pin: Push_crypto.seal draws its nonce here;
   fixed zero bytes make the sealed box reproducible and match
   the SLA harness nonce (G189). *)
let random_bytes count = String.make count '\000'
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
