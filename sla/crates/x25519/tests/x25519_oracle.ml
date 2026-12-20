(* Differential oracle for the x25519 crate: runs the original
   lib/x25519.ml over the same vectors as x25519_harness.sla. *)

let hex_of s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents buf

let unhex h =
  let n = String.length h / 2 in
  String.init n (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let line name value = Printf.printf "%s %s\n" name (hex_of value)

let gen_key i = String.init 32 (fun j -> Char.chr ((i * 37 + j * 11 + 5) mod 256))
let gen_u i = String.init 32 (fun j -> Char.chr ((i * 91 + j * 7 + 3) mod 256))

let err_line name f =
  match (try Ok (f ()) with Invalid_argument msg -> Error msg) with
  | Ok _ -> Printf.printf "%s ok\n" name
  | Error msg -> Printf.printf "%s %s\n" name msg

let () =
  let alice_priv =
    unhex "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a"
  in
  line "rfc_alice_pub" (X25519.derive_public_key alice_priv);
  let v1k = unhex "a546e36bf0527c9d3b16154b82465edd62144c0ac1fc5a18506a2244ba449ac4" in
  let v1u = unhex "e6db6867583030db3594c1a424b15f7c726624ec26b3353b10a903a6d0ab1c4c" in
  line "rfc_v1" (X25519.scalar_mult v1k v1u);
  let iter1 = X25519.scalar_mult X25519.base_point X25519.base_point in
  line "rfc_iter1" iter1;
  line "rfc_iter2" (X25519.scalar_mult iter1 X25519.base_point);
  for i = 0 to 3 do
    line (Printf.sprintf "pub%d" i) (X25519.derive_public_key (gen_key i));
    line (Printf.sprintf "mult%d" i) (X25519.scalar_mult (gen_key i) (gen_u i))
  done;
  let pub0 = X25519.derive_public_key (gen_key 0) in
  let pub1 = X25519.derive_public_key (gen_key 1) in
  line "shared_a" (X25519.scalar_mult (gen_key 0) pub1);
  line "shared_b" (X25519.scalar_mult (gen_key 1) pub0);
  line "edge_zero_u" (X25519.scalar_mult (gen_key 2) (String.make 32 '\000'));
  line "edge_ones_u" (X25519.scalar_mult (gen_key 2) (String.make 32 '\255'));
  let pm1 = Bytes.make 32 '\255' in
  Bytes.set pm1 0 '\236';
  Bytes.set pm1 31 '\127';
  line "edge_pm1_u" (X25519.scalar_mult (gen_key 2) (Bytes.to_string pm1));
  err_line "err_scalar" (fun () -> X25519.scalar_mult "short" (gen_u 0));
  err_line "err_u" (fun () -> X25519.scalar_mult (gen_key 0) "short");
  err_line "err_priv" (fun () -> X25519.derive_public_key "short");
  err_line "err_scalar_first" (fun () -> X25519.scalar_mult "x" "y")
