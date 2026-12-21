(* Oracle for sla/crates/catalog_snapshot: compiles the real
   lib/catalog_snapshot.ml verbatim (oracle_src/catalog_snapshot.ml)
   and dumps the full observable surface of the two exported
   values (raw_length, gzip_base64): lengths, head/tail/slices,
   per-10000-char-chunk and whole-string FNV-1a64/CRC32/Adler32/
   byte-sum checksums over every byte, character-class census,
   padding position, byte-at spot checks, chunk reassembly,
   base64 decode (length, checksums, head/tail bytes, gzip
   header/trailer, ISIZE vs raw_length) and base64 re-encode
   round-trip. The SLA harness mirrors this case for case over
   the cs_* accessors. chunk_oob_len prints the modeled SLA
   accessor contract (empty string out of range); the OCaml
   module itself has no chunk accessor. *)

let b64 = Catalog_snapshot.gzip_base64
let raw_length = Catalog_snapshot.raw_length
let chunk_size = 10000
let chunk_count = (String.length b64 + chunk_size - 1) / chunk_size

let fnv1a64 (s : string) : int64 =
  let h = ref 0xcbf29ce484222325L in
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c)))
             1099511628211L)
    s;
  !h

let crc32 (s : string) : int32 =
  let crc = ref 0xffffffffl in
  String.iter
    (fun c ->
      crc := Int32.logxor !crc (Int32.of_int (Char.code c));
      for _ = 1 to 8 do
        if Int32.logand !crc 1l <> 0l then
          crc := Int32.logxor (Int32.shift_right_logical !crc 1) 0xedb88320l
        else crc := Int32.shift_right_logical !crc 1
      done)
    s;
  Int32.logxor !crc 0xffffffffl

let adler32 (s : string) : int =
  let a = ref 1 and b = ref 0 in
  String.iter
    (fun c ->
      a := (!a + Char.code c) mod 65521;
      b := (!b + !a) mod 65521)
    s;
  (!b lsl 16) lor !a

let byte_sum (s : string) : int =
  let acc = ref 0 in
  String.iter (fun c -> acc := !acc + Char.code c) s;
  !acc

let byte_xor (s : string) : int =
  let acc = ref 0 in
  String.iter (fun c -> acc := !acc lxor Char.code c) s;
  !acc

let hex_of_bytes (s : string) : string =
  let buf = Buffer.create (2 * String.length s) in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents buf

let b64_value (c : char) : int =
  match c with
  | 'A' .. 'Z' -> Char.code c - Char.code 'A'
  | 'a' .. 'z' -> Char.code c - Char.code 'a' + 26
  | '0' .. '9' -> Char.code c - Char.code '0' + 52
  | '+' -> 62
  | '/' -> 63
  | '=' -> 0
  | _ -> -1

let b64_decode (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create (n / 4 * 3) in
  let i = ref 0 in
  while !i + 4 <= n do
    let v0 = b64_value s.[!i] and v1 = b64_value s.[!i + 1] in
    let v2 = b64_value s.[!i + 2] and v3 = b64_value s.[!i + 3] in
    let pad = (if s.[!i + 2] = '=' then 1 else 0)
              + (if s.[!i + 3] = '=' then 1 else 0) in
    let triple = (v0 lsl 18) lor (v1 lsl 12) lor (v2 lsl 6) lor v3 in
    Buffer.add_char buf (Char.chr ((triple lsr 16) land 0xff));
    if pad < 2 then Buffer.add_char buf (Char.chr ((triple lsr 8) land 0xff));
    if pad < 1 then Buffer.add_char buf (Char.chr (triple land 0xff));
    i := !i + 4
  done;
  Buffer.contents buf

let b64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let b64_encode (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create ((n + 2) / 3 * 4) in
  let i = ref 0 in
  while !i < n do
    let rem = n - !i in
    let b0 = Char.code s.[!i] in
    let b1 = if rem > 1 then Char.code s.[!i + 1] else 0 in
    let b2 = if rem > 2 then Char.code s.[!i + 2] else 0 in
    let triple = (b0 lsl 16) lor (b1 lsl 8) lor b2 in
    Buffer.add_char buf b64_alphabet.[(triple lsr 18) land 63];
    Buffer.add_char buf b64_alphabet.[(triple lsr 12) land 63];
    Buffer.add_char buf
      (if rem > 1 then b64_alphabet.[(triple lsr 6) land 63] else '=');
    Buffer.add_char buf (if rem > 2 then b64_alphabet.[triple land 63] else '=');
    i := !i + 3
  done;
  Buffer.contents buf

let () =
  let len = String.length b64 in
  Printf.printf "raw_length=%d\n" raw_length;
  Printf.printf "gzip_base64_len=%d\n" len;
  Printf.printf "chunk_count=%d\n" chunk_count;
  Printf.printf "last_chunk_len=%d\n" (len - (chunk_count - 1) * chunk_size);
  Printf.printf "head100=%s\n" (String.sub b64 0 100);
  Printf.printf "tail100=%s\n" (String.sub b64 (len - 100) 100);
  List.iter
    (fun off -> Printf.printf "slice_%d=%s\n" off (String.sub b64 off 64))
    [ 0; 100; 9999; 10000; 10001; 392632; 785164 ];
  for i = 0 to chunk_count - 1 do
    let start = i * chunk_size in
    let clen = min chunk_size (len - start) in
    let chunk = String.sub b64 start clen in
    Printf.printf "chunk %d len=%d fnv=%016Lx crc32=%08lx sum=%d\n"
      i clen (fnv1a64 chunk) (crc32 chunk) (byte_sum chunk)
  done;
  Printf.printf "whole fnv=%016Lx crc32=%08lx adler32=%08x sum=%d xor=%d\n"
    (fnv1a64 b64) (crc32 b64) (adler32 b64) (byte_sum b64) (byte_xor b64);
  let upper = ref 0 and lower = ref 0 and digit = ref 0 in
  let plus = ref 0 and slash = ref 0 and eq = ref 0 and other = ref 0 in
  let first_eq = ref (-1) and last_eq = ref (-1) in
  String.iteri
    (fun i c ->
      match c with
      | 'A' .. 'Z' -> incr upper
      | 'a' .. 'z' -> incr lower
      | '0' .. '9' -> incr digit
      | '+' -> incr plus
      | '/' -> incr slash
      | '=' ->
          incr eq;
          if !first_eq < 0 then first_eq := i;
          last_eq := i
      | _ -> incr other)
    b64;
  Printf.printf "class upper=%d lower=%d digit=%d plus=%d slash=%d eq=%d other=%d\n"
    !upper !lower !digit !plus !slash !eq !other;
  Printf.printf "first_eq=%d last_eq=%d\n" !first_eq !last_eq;
  List.iter
    (fun i ->
      let code = if i < 0 || i >= len then -1 else Char.code b64.[i] in
      Printf.printf "byte_at %d=%d\n" i code)
    [ -1; 0; 1; 99; 100; 9999; 10000; 392632; 785263; 785264 ];
  Printf.printf "chunk_oob_len=0\n";
  let reassembled =
    String.concat ""
      (List.init chunk_count (fun i ->
           let start = i * chunk_size in
           String.sub b64 start (min chunk_size (len - start))))
  in
  Printf.printf "chunk_concat_eq=%d\n" (if reassembled = b64 then 1 else 0);
  Printf.printf "full_twice_eq=%d\n"
    (if String.sub b64 0 len = b64 then 1 else 0);
  let decoded = b64_decode b64 in
  let dlen = String.length decoded in
  Printf.printf "decoded_len=%d\n" dlen;
  Printf.printf "decoded fnv=%016Lx crc32=%08lx adler32=%08x sum=%d\n"
    (fnv1a64 decoded) (crc32 decoded) (adler32 decoded) (byte_sum decoded);
  Printf.printf "decoded_head16=%s\n" (hex_of_bytes (String.sub decoded 0 16));
  Printf.printf "decoded_tail16=%s\n"
    (hex_of_bytes (String.sub decoded (dlen - 16) 16));
  Printf.printf "gzip_header10=%s\n" (hex_of_bytes (String.sub decoded 0 10));
  let trailer_crc =
    let v = ref 0l in
    for k = 0 to 3 do
      v := Int32.logor !v
             (Int32.shift_left (Int32.of_int (Char.code decoded.[dlen - 8 + k]))
                (8 * k))
    done;
    !v
  in
  let isize =
    let v = ref 0 in
    for k = 0 to 3 do
      v := !v lor (Char.code decoded.[dlen - 4 + k] lsl (8 * k))
    done;
    !v
  in
  Printf.printf "gzip_trailer_crc32=%08lx\n" trailer_crc;
  Printf.printf "gzip_isize=%d isize_eq_raw=%d\n" isize
    (if isize = raw_length mod 4294967296 then 1 else 0);
  let reencoded = b64_encode decoded in
  Printf.printf "reencode_eq=%d reencode_len=%d\n"
    (if reencoded = b64 then 1 else 0) (String.length reencoded);
  Printf.printf "ratio_permille=%d\n" (dlen * 1000 / raw_length);
  Printf.printf "raw_mod_2_32=%d\n" (raw_length mod 4294967296)
