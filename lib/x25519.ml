(* X25519 (RFC 7748) pure implementation, aligned with
   packages/core/src/machine/x25519.workerd.ts: scalarMult,
   derivePublicKey and BASE. The original workerd variant is a
   software ladder because workerd has no X25519; this port is the
   same ladder over a small base-2^16 bignum modulo 2^255-19.
   Inputs are never mutated; non-32-byte keys raise
   Invalid_argument (the original throws RangeError). *)

let base_point =
  let b = Bytes.make 32 '\000' in
  Bytes.set b 0 '\009';
  Bytes.to_string b

(* Field elements: 16 little-endian 16-bit limbs, value < p. *)
type fe = int array

let p : fe =
  (* 2^255 - 19 *)
  let a = Array.make 16 0xffff in
  a.(0) <- 0xffed;
  a.(15) <- 0x7fff;
  a

let zero () : fe = Array.make 16 0
let one () : fe = let a = zero () in a.(0) <- 1; a
let copy (a : fe) : fe = Array.copy a

let compare_fe (a : fe) (b : fe) =
  let rec loop i =
    if i < 0 then 0
    else if a.(i) <> b.(i) then compare a.(i) b.(i)
    else loop (i - 1)
  in
  loop 15

(* a - b, assuming a >= b *)
let sub_raw (a : fe) (b : fe) : fe =
  let r = zero () in
  let borrow = ref 0 in
  for i = 0 to 15 do
    let v = a.(i) - b.(i) - !borrow in
    if v < 0 then begin
      r.(i) <- v + 65536;
      borrow := 1
    end
    else begin
      r.(i) <- v;
      borrow := 0
    end
  done;
  r

let addmod (a : fe) (b : fe) : fe =
  let r = zero () in
  let carry = ref 0 in
  for i = 0 to 15 do
    let v = a.(i) + b.(i) + !carry in
    r.(i) <- v land 0xffff;
    carry := v lsr 16
  done;
  (* r may be >= p (carry out means r + 2^256, and 2^256 mod p = 38) *)
  let r =
    if !carry = 0 then r
    else begin
      let r = copy r in
      let carry = ref 38 in
      for i = 0 to 15 do
        let v = r.(i) + !carry in
        r.(i) <- v land 0xffff;
        carry := v lsr 16
      done;
      r
    end
  in
  if compare_fe r p >= 0 then sub_raw r p else r

let submod (a : fe) (b : fe) : fe =
  if compare_fe a b >= 0 then sub_raw a b
  else begin
    (* a + p - b, computed raw: a + p < 2^256 so no overflow *)
    let sum = zero () in
    let carry = ref 0 in
    for i = 0 to 15 do
      let v = a.(i) + p.(i) + !carry in
      sum.(i) <- v land 0xffff;
      carry := v lsr 16
    done;
    sub_raw sum b
  end

let mulmod (a : fe) (b : fe) : fe =
  (* schoolbook product, then fold high limbs: 2^256 mod p = 38 *)
  let prod = Array.make 32 0 in
  for i = 0 to 15 do
    for j = 0 to 15 do
      prod.(i + j) <- prod.(i + j) + (a.(i) * b.(j))
    done
  done;
  let normalize limbs =
    let carry = ref 0 in
    Array.iteri
      (fun i v ->
        let v = v + !carry in
        limbs.(i) <- v land 0xffff;
        carry := v lsr 16)
      limbs;
    !carry
  in
  ignore (normalize prod);
  (* fold limbs 16..31 into 0..15 multiplied by 38, twice *)
  let fold limbs =
    let out = Array.make 17 0 in
    for i = 0 to 15 do
      out.(i) <- limbs.(i) + (38 * limbs.(i + 16))
    done;
    out
  in
  let folded = fold prod in
  let carry = normalize folded in
  let result = Array.sub folded 0 16 in
  (* remaining carry (limb 16 and beyond) folds by 38 again *)
  let extra = (folded.(16) + (carry lsl 16)) * 38 in
  let carry = ref extra in
  for i = 0 to 15 do
    let v = result.(i) + !carry in
    result.(i) <- v land 0xffff;
    carry := v lsr 16
  done;
  if !carry <> 0 then begin
    let carry = ref (!carry * 38) in
    for i = 0 to 15 do
      let v = result.(i) + !carry in
      result.(i) <- v land 0xffff;
      carry := v lsr 16
    done
  end;
  if compare_fe result p >= 0 then sub_raw result p else result

let sqr a = mulmod a a

let invmod (a : fe) : fe =
  (* a^(p-2) by square-and-multiply; p-2 = 2^255-21 *)
  let exp = copy p in
  exp.(0) <- exp.(0) - 2;
  let result = ref (one ()) in
  let acc = ref (copy a) in
  for i = 0 to 254 do
    let bit = (exp.(i / 16) lsr (i mod 16)) land 1 in
    if bit = 1 then result := mulmod !result !acc;
    acc := sqr !acc
  done;
  !result

let decode_u (s : string) : fe =
  let a = zero () in
  for i = 0 to 15 do
    a.(i) <-
      Char.code s.[2 * i] lor (Char.code s.[(2 * i) + 1] lsl 8)
  done;
  (* mask the top bit, then reduce mod p *)
  a.(15) <- a.(15) land 0x7fff;
  if compare_fe a p >= 0 then sub_raw a p else a

let encode (a : fe) : string =
  let buf = Bytes.make 32 '\000' in
  for i = 0 to 15 do
    Bytes.set buf (2 * i) (Char.chr (a.(i) land 0xff));
    Bytes.set buf ((2 * i) + 1) (Char.chr (a.(i) lsr 8))
  done;
  Bytes.to_string buf

let clamp (k : string) : int array =
  let bytes = Array.init 32 (fun i -> Char.code k.[i]) in
  bytes.(0) <- bytes.(0) land 248;
  bytes.(31) <- (bytes.(31) land 127) lor 64;
  bytes

let check_length name s =
  if String.length s <> 32 then
    invalid_arg (name ^ " must be 32 bytes")

(* RFC 7748 Montgomery ladder, a24 = 121665 *)
let scalar_mult (k : string) (u : string) : string =
  check_length "scalar" k;
  check_length "u-coordinate" u;
  let scalar = clamp k in
  let x1 = decode_u u in
  let x2 = ref (one ()) in
  let z2 = ref (zero ()) in
  let x3 = ref (copy x1) in
  let z3 = ref (one ()) in
  let swap = ref 0 in
  let a24 = let a = zero () in a.(0) <- 121665 land 0xffff; a.(1) <- 121665 lsr 16; a in
  let cswap bit a b =
    if bit = 1 then begin
      let tmp = !a in
      a := !b;
      b := tmp
    end
  in
  for t = 254 downto 0 do
    let bit = (scalar.(t / 8) lsr (t mod 8)) land 1 in
    swap := !swap lxor bit;
    cswap !swap x2 x3;
    cswap !swap z2 z3;
    swap := bit;
    let a = addmod !x2 !z2 in
    let aa = sqr a in
    let b = submod !x2 !z2 in
    let bb = sqr b in
    let e = submod aa bb in
    let c = addmod !x3 !z3 in
    let d = submod !x3 !z3 in
    let da = mulmod d a in
    let cb = mulmod c b in
    x3 := sqr (addmod da cb);
    z3 := mulmod x1 (sqr (submod da cb));
    x2 := mulmod aa bb;
    z2 := mulmod e (addmod aa (mulmod a24 e))
  done;
  cswap !swap x2 x3;
  cswap !swap z2 z3;
  encode (mulmod !x2 (invmod !z2))

let derive_public_key (k : string) : string =
  check_length "private key" k;
  scalar_mult k base_point
