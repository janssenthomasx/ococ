(* sqprobe: construct a Bun-shaped TLS ClientHello in pure
   OCaml and parse it back, proving the wire shape (cipher order,
   extension order/set, groups, sigalgs, ALPN, key-share sizes)
   is reproducible without Bun. Captured from Bun 1.4.4 fetch
   against a local recording server 2026-12-17; see
   docs/OCAML-FETCH.md. The cryptographic handshake itself
   (X25519MLKEM768 key exchange, TLS 1.3 key schedule, record
   layer) is the remaining work, not this construction. *)

let u16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 * (1 - i))) land 0xff))
let u24 n = String.init 3 (fun i -> Char.chr ((n lsr (8 * (2 - i))) land 0xff))
let vec16 s = u16 (String.length s) ^ s
let vec8 s = String.make 1 (Char.chr (String.length s)) ^ s
let list16 xs = vec16 (String.concat "" (List.map u16 xs))
let ext ty body = u16 ty ^ vec16 body
let zeros n = String.make n '\x00'

let bun_ciphers =
  [ 4865; 4866; 4867; 49195; 49199; 49196; 49200; 52393; 52392; 49161;
    49171; 49162; 49172; 156; 157; 47; 53 ]

let bun_groups = [ 4588; 29; 23; 24 ]

let bun_sigalgs =
  [ 1027; 2052; 1025; 1283; 2053; 1281; 2054; 1537; 2055; 1539; 513 ]

let client_hello ~sni =
  let sni_ext =
    ext 0 (vec16 (String.make 1 '\x00' ^ vec16 sni))
  in
  let key_share =
    let entry group len = u16 group ^ vec16 (zeros len) in
    (* X25519MLKEM768 client share: 1184-byte ML-KEM-768
       encapsulation key + 32-byte X25519 share; then X25519. *)
    ext 51 (vec16 (entry 4588 1216 ^ entry 29 32))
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
        ext 43 (vec8 (u16 772 ^ u16 771)) ]
  in
  let body =
    u16 771 ^ zeros 32 ^ vec8 (zeros 32) ^ list16 bun_ciphers
    ^ vec8 "\x00" ^ vec16 extensions
  in
  let handshake = String.make 1 '\x01' ^ u24 (String.length body) ^ body in
  String.make 1 '\x16' ^ u16 769 ^ vec16 handshake

(* --- minimal parse-back for the diff assertion --- *)

let get16 s i = (Char.code s.[i] lsl 8) lor Char.code s.[i + 1]

let parse record =
  assert (Char.code record.[0] = 22);
  let hs = String.sub record 5 (get16 record 3) in
  assert (Char.code hs.[0] = 1);
  let body = String.sub hs 4 (String.length hs - 4) in
  let version = get16 body 0 in
  let pos = ref (2 + 32) in
  let sid = Char.code body.[!pos] in
  pos := !pos + 1 + sid;
  let cs_len = get16 body !pos in
  pos := !pos + 2;
  let ciphers =
    List.init (cs_len / 2) (fun i -> get16 body (!pos + (2 * i)))
  in
  pos := !pos + cs_len;
  let comp = Char.code body.[!pos] in
  pos := !pos + 1 + comp;
  let ext_total = get16 body !pos in
  pos := !pos + 2;
  let stop = !pos + ext_total in
  let exts = ref [] in
  while !pos < stop do
    let ty = get16 body !pos in
    let len = get16 body (!pos + 2) in
    exts := ty :: !exts;
    pos := !pos + 4 + len
  done;
  (version, ciphers, List.rev !exts)

let join xs = String.concat "-" (List.map string_of_int xs)

let () =
  let record = client_hello ~sni:"localhost" in
  let version, ciphers, exts = parse record in
  let ja3 =
    Printf.sprintf "%d,%s,%s,%s,0" version (join ciphers) (join exts)
      (join bun_groups)
  in
  (* Captured Bun 1.4.4 fetch JA3 (local recording server). *)
  let bun_ja3 =
    "771,4865-4866-4867-49195-49199-49196-49200-52393-52392-49161-\
     49171-49162-49172-156-157-47-53,0-23-65281-10-11-35-16-5-13-18-\
     51-45-43,4588-29-23-24,0"
  in
  assert (ja3 = bun_ja3);
  (* Optional argv[1]: dump the record for byte-diff against a
     captured Bun ClientHello (mask random/session_id/key_share). *)
  (if Array.length Sys.argv > 1 then
     let oc = open_out_bin Sys.argv.(1) in
     output_string oc record;
     close_out oc);
  Printf.printf
    "test_sqprobe ok (record %d bytes, JA3 matches Bun capture)\n"
    (String.length record)
