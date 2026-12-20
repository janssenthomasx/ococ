(* openapi_snapshot differential oracle: identity checks over
   the bundled payload (lengths, FNV-1a 64 over the full
   base64 text, head/tail slices, sampled bytes). *)

let fnv s =
  let h = ref 0xcbf29ce484222325L in
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c))) 0x100000001b3L)
    s;
  !h

let () =
  let b64 = Openapi_snapshot.gzip_base64 in
  Printf.printf "raw_length=%d\n" Openapi_snapshot.raw_length;
  Printf.printf "b64_len=%d\n" (String.length b64);
  Printf.printf "fnv=%Ld\n" (fnv b64);
  Printf.printf "head=%s\n" (String.sub b64 0 64);
  Printf.printf "tail=%s\n" (String.sub b64 (String.length b64 - 64) 64);
  let n = String.length b64 in
  List.iter
    (fun i -> Printf.printf "byte_%d=%d\n" i (Char.code b64.[i]))
    [ 0; 1; 100; 1000; 10000; 30000; 50000; n - 2; n - 1 ];
  (* chunk-boundary slices *)
  List.iter
    (fun i -> Printf.printf "slice_%d=%s\n" i (String.sub b64 i 16))
    [ 96; 192; 960; 9600; 48000 ]
