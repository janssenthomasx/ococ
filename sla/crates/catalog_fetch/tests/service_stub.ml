(* Copied verbatim from lib/service.ml: the only Service surface
   Models_catalog uses (cache_key). *)

let sha1_hex input =
  let len = String.length input in
  let bitlen = Int64.mul (Int64.of_int len) 8L in
  let padded_len = ((len + 9 + 63) / 64) * 64 in
  let msg = Bytes.make padded_len '\000' in
  Bytes.blit_string input 0 msg 0 len;
  Bytes.set msg len '\128';
  for i = 0 to 7 do
    Bytes.set msg (padded_len - 1 - i)
      (Char.chr
         (Int64.to_int (Int64.shift_right_logical bitlen (8 * i)) land 0xff))
  done;
  let ( <<< ) x n =
    Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n))
  in
  let h =
    [|
      0x67452301l; 0xEFCDAB89l; 0x98BADCFEl; 0x10325476l; 0xC3D2E1F0l;
    |]
  in
  let w = Array.make 80 0l in
  for chunk = 0 to padded_len / 64 - 1 do
    for i = 0 to 15 do
      let o = (chunk * 64) + (i * 4) in
      w.(i) <-
        Int32.logor
          (Int32.shift_left (Int32.of_int (Char.code (Bytes.get msg o))) 24)
          (Int32.logor
             (Int32.shift_left
                (Int32.of_int (Char.code (Bytes.get msg (o + 1))))
                16)
             (Int32.logor
                (Int32.shift_left
                   (Int32.of_int (Char.code (Bytes.get msg (o + 2))))
                   8)
                (Int32.of_int (Char.code (Bytes.get msg (o + 3))))))
    done;
    for i = 16 to 79 do
      w.(i) <-
        (Int32.logxor w.(i - 3)
           (Int32.logxor w.(i - 8) (Int32.logxor w.(i - 14) w.(i - 16))))
        <<< 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) in
    let d = ref h.(3) and e = ref h.(4) in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          ( Int32.logor
              (Int32.logand !b !c)
              (Int32.logand (Int32.lognot !b) !d),
            0x5A827999l )
        else if i < 40 then
          (Int32.logxor !b (Int32.logxor !c !d), 0x6ED9EBA1l)
        else if i < 60 then
          ( Int32.logor (Int32.logand !b !c)
              (Int32.logor (Int32.logand !b !d) (Int32.logand !c !d)),
            0x8F1BBCDCl )
        else (Int32.logxor !b (Int32.logxor !c !d), 0xCA62C1D6l)
      in
      let temp =
        Int32.add
          (Int32.add
             (Int32.add (!a <<< 5) f)
             (Int32.add !e k))
          w.(i)
      in
      e := !d;
      d := !c;
      c := !b <<< 30;
      b := !a;
      a := temp
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e
  done;
  let buf = Buffer.create 40 in
  Array.iter (fun x -> Printf.bprintf buf "%08lx" x) h;
  Buffer.contents buf

(* --- channel, filenames, default port (service-config.ts) --- *)

(* OPENCODE_CHANNEL is a build-time constant in the original; an
   unchannelled build is "local". *)
