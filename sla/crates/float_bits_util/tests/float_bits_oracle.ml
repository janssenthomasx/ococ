(* Differential oracle for the float_bits_util crate:
   OCaml Int64.bits_of_float / float_of_bits. *)

(* NaN sign/payload is unobservable in SLA (GAPS.md G6): both
   sides canonicalize NaN to 0x7ff8000000000000. Every non-NaN
   value is compared by exact bits. *)
let hexbits f =
  if f <> f then "7ff8000000000000"
  else Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let () =
  let floats =
    [
      0.0;
      -0.0;
      1.5;
      -61.0;
      0.1;
      1e300;
      5e-324;
      2.2250738585072014e-308;
      1.7976931348623157e308;
      infinity;
      neg_infinity;
      0.0 /. 0.0;
      3.141592653589793;
      1e-300;
      123456789.123456789;
      -2.5e-10;
      9007199254740993.0;
      0.5;
      -0.5;
      1e22;
    ]
  in
  List.iteri
    (fun i x ->
      let rt = Int64.float_of_bits (Int64.bits_of_float x) in
      Printf.printf "F%d bits=%s rt=%s eq=%d\n" i (hexbits x) (hexbits rt)
        (if rt = x then 1 else 0))
    floats
